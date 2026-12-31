//! Execution of procedural statement bodies.
//!
//! [`execute_statements`] runs a `Vec<ProceduralStatements>` — the body of an
//! `always` or `initial` block — against a [`StateStore`] by compiling it with
//! [`Program::compile`] and running it to completion. It is the piece that
//! knows Verilog's two assignment flavours apart:
//!
//! * **Blocking** (`=`) evaluates its right hand side and writes the target
//!   immediately, so a later statement in the same block observes the new
//!   value.
//! * **Non-blocking** (`<=`) evaluates its right hand side *now*, against the
//!   values in the store as they are at that point, but defers the write. The
//!   deferred writes are returned as [`PendingUpdate`]s and land together when
//!   the caller runs [`commit_updates`].
//!
//! That is why `a <= b; b <= a;` swaps the two signals while `a = b; b = a;`
//! leaves both holding the original `b`.
//!
//! ```text
//! let pending = execute_statements(&block.statements, &mut store, &mut tasks)?;
//! let changed = commit_updates(pending, &mut store)?;
//! ```
//!
//! Deciding *when* a block runs is not this module's job — it executes a body
//! start to finish and hands the deferred writes back to a scheduler. A body
//! that suspends part way through, on a `#delay`, is beyond what a caller of
//! this entry point can express: use [`resume`] directly for that.

use crate::parsers::behavior::ProceduralStatements;
use crate::parsers::expr::{Expression, WordSelectKind};
use crate::parsers::identifier::Identifier;
use crate::register::{Register, REAL_WIDTH};
use crate::simulator::eval::{
    eval, eval_sized, indexed_select_indices, indexed_select_width, packed_select_indices,
    select_index, EvalError, MAX_SELECT_WIDTH, SELF_DETERMINED,
};
use crate::simulator::program::{
    resume, Program, Resume, TaskTable, ACTIVATION_UNSUPPORTED, DELAY_UNSUPPORTED,
    FORK_TIMING_UNSUPPORTED, WAIT_UNSUPPORTED,
};
use crate::simulator::runner::SimulationError;
use crate::simulator::state_store::{Drive, DriveLevel, StateStore};
use crate::simulator::tasks::TaskContext;

/// An assignment target after its name and bit indices have been worked out,
/// so that writing it needs no further evaluation.
///
/// Resolving up front is what makes a deferred non-blocking write well defined:
/// the bits it lands on are the ones the left hand side named when the
/// statement ran, not the ones it would name after the rest of the block has
/// finished.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ResolvedTarget {
    /// A whole signal, as in `q <= d;`. Held as the identifier the design
    /// wrote, so the store position cached on it rides along: a write to it
    /// then finds its signal by position rather than by hashing the name.
    Whole(Identifier),
    /// A bit or part select, held as the declared bit indices it names, most
    /// significant first: `q[3:1] <= d;` resolves to `[3, 2, 1]`.
    Bits { name: String, indices: Vec<i64> },
    /// One word of a memory, as in `mem[addr] <= d;` or `a[i][j] <= d;`.
    /// Written the same way as a bit select and told apart from one by the
    /// declaration alone; `address` holds one index per declared dimension.
    Word { name: String, address: Vec<i64> },
    /// Bits of one word of a memory, as in `mem[addr][3:1] <= d;` — the
    /// brackets of a [`Expression::WordSelect`], all already resolved, with
    /// the word's address split from the bits inside it.
    WordBits {
        name: String,
        address: Vec<i64>,
        indices: Vec<i64>,
    },
    /// A named event, as in `-> done;`. It holds no value, so the write that
    /// lands on it is a trigger and whatever was evaluated for it is dropped.
    Event(String),
    /// `{a, b, c} = v;` — several targets sharing one value, most significant
    /// part first.
    ///
    /// The only target that names more than one signal, which is why the
    /// paths that assume a single one check for it rather than trusting
    /// [`ResolvedTarget::name`].
    Parts(Vec<ResolvedTarget>),
    /// A select whose index is not a known number, on the left of an
    /// assignment. The LRM says such a write is ignored — as a write out of
    /// range already is — and iverilog leaves the target untouched, so this is
    /// a target the write lands nowhere in rather than an error.
    Nowhere,
}

impl ResolvedTarget {
    /// The signal this target writes into.
    ///
    /// A [`ResolvedTarget::Parts`] names several, so this reports the first —
    /// which is only ever asked of it by a caller that has already established
    /// the target is a single signal. `is_multiple` is how those callers ask.
    /// A whole signal by name, for a target that has no identifier of its
    /// own to carry.
    pub fn whole(name: impl Into<String>) -> ResolvedTarget {
        ResolvedTarget::Whole(Identifier::new(name.into()))
    }

    pub fn name(&self) -> &str {
        match self {
            ResolvedTarget::Whole(id) => &id.name,
            ResolvedTarget::Bits { name, .. } => name,
            ResolvedTarget::Word { name, .. } => name,
            ResolvedTarget::WordBits { name, .. } => name,
            ResolvedTarget::Event(name) => name,
            ResolvedTarget::Nowhere => "",
            ResolvedTarget::Parts(parts) => parts.first().map_or("", |part| part.name()),
        }
    }

    /// Whether this target names more than one signal.
    pub fn is_multiple(&self) -> bool {
        matches!(self, ResolvedTarget::Parts(_))
    }

    /// Every signal this target writes into, each named once.
    ///
    /// A [`ResolvedTarget::Parts`] is the only one that names more than one,
    /// and it is what a drive installed on a concatenation — `assign {a, b} =
    /// e;` — has to be found under: the precedence rule is asked per *signal*,
    /// so a drive has to answer for each of the signals it holds.
    pub fn names(&self) -> Vec<&str> {
        let mut names = Vec::new();
        self.push_names(&mut names);
        names
    }

    fn push_names<'a>(&'a self, names: &mut Vec<&'a str>) {
        match self {
            ResolvedTarget::Parts(parts) => {
                for part in parts {
                    part.push_names(names);
                }
            }
            ResolvedTarget::Nowhere => {}
            other => {
                let name = other.name();
                if !names.contains(&name) {
                    names.push(name);
                }
            }
        }
    }

    /// The memory address this target names, if it is a word of one.
    ///
    /// It is the second half of a memory target's identity: `foo[0]` and
    /// `foo[1]` share a *name* and are two different places, so anything that
    /// asks "is this the same target?" has to ask this as well. Two drivers of
    /// one word resolve against each other and a `force` on one word holds
    /// nothing about the other. A multi-dimensional array's address is every
    /// index of it, for the same reason.
    pub fn word_address(&self) -> Option<&[i64]> {
        match self {
            ResolvedTarget::Word { address, .. } | ResolvedTarget::WordBits { address, .. } => {
                Some(address)
            }
            _ => None,
        }
    }

    /// How many bits the target holds, which is the width context the right
    /// hand side of the assignment is evaluated in.
    ///
    /// A name the store does not have reports [`SELF_DETERMINED`] rather than
    /// a guess: the write is about to fail with
    /// [`SimulationError::UnknownSignal`] anyway, and a made up width would
    /// change the value it failed with.
    pub fn width(&self, state: &StateStore) -> usize {
        // A `real` target imposes no width at all: it is not a number of bits,
        // so the right hand side sizes itself. `real r; reg [7:0] a, b;
        // r = a * b;` multiplies in eight bits — 200 * 2 is 144 — where a
        // sixty-four bit context would make it 400. iverilog agrees.
        if self.is_real(state) {
            return SELF_DETERMINED;
        }
        match self {
            ResolvedTarget::Whole(id) => state
                .signal_of(id)
                .map_or(SELF_DETERMINED, |signal| signal.width()),
            ResolvedTarget::Bits { indices, .. } => indices.len(),
            // A word is as wide as the memory's element, which is a property of
            // the declaration rather than of the address being written.
            ResolvedTarget::Word { name, .. } => state
                .memory(name)
                .map_or(SELF_DETERMINED, |memory| memory.width()),
            // A select inside a word is as wide as the bits it names, the same
            // as a select inside a signal.
            ResolvedTarget::WordBits { indices, .. } => indices.len(),
            // Nothing is written into an event, so the value a trigger carries
            // is sized by itself and then thrown away.
            ResolvedTarget::Event(_) => SELF_DETERMINED,
            // A write to nowhere is discarded, so its value sizes itself.
            ResolvedTarget::Nowhere => SELF_DETERMINED,
            // A concatenation is as wide as its parts add up to, which is what
            // sizes the right hand side that fills it.
            ResolvedTarget::Parts(parts) => parts.iter().map(|part| part.width(state)).sum(),
        }
    }

    /// Whether the target holds a `real`, which is what says a value written
    /// into it has to be *converted* rather than resized.
    ///
    /// A design with no real in it answers without hashing a name, the same
    /// shape `any_signed` and `any_memory` use. A bit or part select is never
    /// real: a `real` has no bits to select from. Neither is a concatenation,
    /// which is a run of bits however they were declared — so a real written
    /// into one is converted to an integer first and then split, rather than
    /// having its IEEE-754 encoding sliced up.
    pub fn is_real(&self, state: &StateStore) -> bool {
        if !state.any_real() {
            return false;
        }
        match self {
            ResolvedTarget::Whole(id) => state.signal_of(id).is_some_and(|signal| signal.is_real()),
            ResolvedTarget::Word { name, .. } => {
                state.memory(name).is_some_and(|memory| memory.is_real())
            }
            // Nothing is written through a select with no known index, so there
            // is nothing to convert into.
            ResolvedTarget::Bits { .. }
            | ResolvedTarget::WordBits { .. }
            | ResolvedTarget::Event(_)
            | ResolvedTarget::Parts(_)
            | ResolvedTarget::Nowhere => false,
        }
    }
}

/// A non-blocking (`<=`) update: a resolved target plus the value its right
/// hand side produced, waiting to be written.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingUpdate {
    target: ResolvedTarget,
    value: Register,
    /// When the write lands, for the one form that is not "at the end of this
    /// delta cycle": `a <= #5 b;`, whose right hand side is read now and whose
    /// write is scheduled without suspending the block.
    ///
    /// `None` is the ordinary non-blocking update, committed by
    /// [`commit_updates`] as soon as the block that queued it stops.
    at: Option<i64>,
}

impl PendingUpdate {
    /// Queues `value` to be written into `target` at the end of this delta
    /// cycle.
    pub fn new(target: ResolvedTarget, value: Register) -> Self {
        PendingUpdate {
            target,
            value,
            at: None,
        }
    }

    /// Queues `value` to be written into `target` at simulated time `at`.
    ///
    /// The value is the one the right hand side had when the statement ran —
    /// that is the whole point of an intra-assignment control — so it is
    /// carried here rather than re-read when the write lands.
    pub fn scheduled(target: ResolvedTarget, value: Register, at: i64) -> Self {
        PendingUpdate {
            target,
            value,
            at: Some(at),
        }
    }

    /// When the write lands, or `None` for an ordinary non-blocking update.
    pub fn at(&self) -> Option<i64> {
        self.at
    }

    /// Where the update will be written.
    pub fn target(&self) -> &ResolvedTarget {
        &self.target
    }

    /// The value the right hand side produced when the statement ran.
    pub fn value(&self) -> &Register {
        &self.value
    }
}

/// Runs `statements` to completion, applying every blocking assignment
/// immediately and collecting every non-blocking one for [`commit_updates`].
///
/// A block that suspends on a `#delay` cannot be reported through this
/// signature — the caller would have nowhere to keep the resume point — so a
/// suspension is [`SimulationError::Unsupported`]. Whatever ran before the
/// delay has already landed in `store`.
pub fn execute_statements(
    statements: &[ProceduralStatements],
    store: &mut StateStore,
    tasks: &mut TaskContext,
) -> Result<Vec<PendingUpdate>, SimulationError> {
    // Nothing that reaches this entry point has a task table to hand: it is
    // the run-to-completion path, and a task's body is inlined by the compiler
    // that elaboration drives. A task enabled here is `UnknownTask` by name.
    let program = Program::compile(statements, &TaskTable::new())?;
    match resume(&program, 0, store, tasks)? {
        Resume::Halted { pending } => Ok(pending),
        Resume::Suspended { .. } => Err(DELAY_UNSUPPORTED),
        Resume::Waiting { .. } => Err(WAIT_UNSUPPORTED),
        // A `disable` of a block this body is inside never gets here — it is a
        // jump. One naming anything else reaches for a block only the driver
        // holds, and this entry point has no driver behind it.
        Resume::Disabled { scope, .. } => Err(SimulationError::UnknownScope(scope)),
        // Threads are the driver's to hand out, and this is the entry point
        // with no driver behind it.
        Resume::Forked { .. } | Resume::BranchDone { .. } => Err(FORK_TIMING_UNSUPPORTED),
        Resume::Enabled { .. } => Err(ACTIVATION_UNSUPPORTED),
    }
}

/// Applies deferred non-blocking updates in the order they were queued,
/// reporting whether any stored state actually moved.
pub fn commit_updates(
    updates: Vec<PendingUpdate>,
    store: &mut StateStore,
) -> Result<bool, SimulationError> {
    let mut changed = false;
    for update in updates {
        // A scheduled write is not this delta cycle's business; the runner
        // holds it until its time comes. Committing it here would land it
        // immediately and lose the delay entirely.
        if update.at.is_some() {
            continue;
        }
        changed |= drive_resolved(store, &update.target, &update.value)?;
    }
    Ok(changed)
}

pub fn range_width(range: (i64, i64)) -> usize {
    ((range.0 - range.1).unsigned_abs() + 1) as usize
}

/// How the brackets of a [`Expression::WordSelect`] divide into the word's
/// address and the select inside that word.
pub struct WordSelectSplit {
    /// How many of the *leading* brackets are addresses. The final bracket is
    /// counted by `selects_within` instead, since it is the only one that may
    /// be a range.
    pub leading: usize,
    /// Whether the final bracket selects bits *inside* the word rather than
    /// being the innermost address. `mem[i][3:0]` selects within; `a[i][j]` of
    /// a two-dimensional array does not.
    pub selects_within: bool,
}

/// How many of a word select's brackets could be an address: the leading plain
/// indices, plus the final bracket when that is a plain index too.
///
/// A part or indexed part select can only ever be a select *inside* a word — no
/// dimension of an unpacked array is addressed by a range — so it is never one.
pub fn address_brackets(leading: usize, select: &WordSelectKind) -> usize {
    leading + usize::from(matches!(select, WordSelectKind::Bit(_)))
}

/// Divides `leading + 1` brackets between the `declared` addresses of an array
/// and a select inside the word they name, or `None` when they cannot be
/// divided at all.
///
/// The declaration is the only thing that can decide this: `m[i][j]` is a word
/// of a two-dimensional array and a *bit of a word* of a one-dimensional one,
/// and the expression alone says nothing. Anything that names neither — a
/// partial address, one index too many, or a range where an address belongs —
/// is `None`, and the caller reports it by name rather than reading a word the
/// design did not ask for.
pub fn word_select_split(
    leading: usize,
    select: &WordSelectKind,
    declared: usize,
) -> Option<WordSelectSplit> {
    if address_brackets(leading, select) < declared || leading > declared {
        return None;
    }
    Some(WordSelectSplit {
        leading: leading.min(declared),
        selects_within: leading == declared,
    })
}

/// Works out which bits an assignment's left hand side names.
pub fn resolve_target(
    state: &StateStore,
    target: &Expression,
) -> Result<ResolvedTarget, SimulationError> {
    // A select on a packed array counts elements, and `packed_select_indices`
    // is the one mapping to flat bits — the evaluator reads through the same
    // one. A design with no packed array answers with one length check.
    if let Expression::BitSelect(id, _)
    | Expression::PartSelect(id, _, _)
    | Expression::IndexedPartSelect { id, .. }
    | Expression::WordSelect { id, .. } = target
    {
        if let Some(shape) = state.packed(&id.name) {
            return Ok(match packed_select_indices(target, shape, state)? {
                Some(indices) => ResolvedTarget::Bits {
                    name: id.name.clone(),
                    indices,
                },
                None => ResolvedTarget::Nowhere,
            });
        }
    }
    match target {
        Expression::Identifier(id) => {
            if state.position_of(id).is_none() {
                // A name that is not a signal may still be a declared event,
                // which `-> done;` writes to. Only a miss on the signal map
                // asks, so an ordinary assignment costs no hash at all once
                // the identifier has cached where its signal is.
                if state.is_event(&id.name) {
                    return Ok(ResolvedTarget::Event(id.name.clone()));
                }
                return Err(SimulationError::UnknownSignal(id.name.clone()));
            }
            Ok(ResolvedTarget::Whole(id.clone()))
        }
        Expression::BitSelect(id, index) => {
            // `a[3] = …` writes a bit and `m[3] = …` writes a word; the syntax
            // is the same and the declaration is what decides. `any_memory`
            // answers for a design that declares none without hashing the name.
            if state.any_memory() {
                if let Some(memory) = state.memory(&id.name) {
                    // One bracket names a word only of a one-dimensional
                    // array. `a[i]` of `reg [7:0] a [0:3][0:15];` is a whole
                    // *row*, which nothing here can hold, so it is named
                    // rather than silently read as the row's first word.
                    if memory.dimensions() != 1 {
                        return Err(EvalError::ArrayDimensions {
                            name: id.name.clone(),
                            declared: memory.dimensions(),
                            used: 1,
                        }
                        .into());
                    }
                    return Ok(ResolvedTarget::Word {
                        name: id.name.clone(),
                        address: match known_index(state, index)? {
                            Some(index) => vec![index],
                            None => return Ok(ResolvedTarget::Nowhere),
                        },
                    });
                }
            }
            Ok(ResolvedTarget::Bits {
                name: id.name.clone(),
                indices: vec![match known_index(state, index)? {
                    Some(index) => index,
                    None => return Ok(ResolvedTarget::Nowhere),
                }],
            })
        }
        Expression::PartSelect(id, first, second) => {
            let (Some(first), Some(second)) =
                (known_index(state, first)?, known_index(state, second)?)
            else {
                return Ok(ResolvedTarget::Nowhere);
            };
            // A nonsense range — `a[1000000:0]`, or one whose bounds came out
            // of a parameter that is not what the design meant — names more
            // bits than any register has. Refusing it here is what stops the
            // `collect` below from trying to allocate the whole span; the
            // evaluator has always guarded its own copy of this.
            let selected = (first - second).unsigned_abs() as usize + 1;
            if selected > MAX_SELECT_WIDTH {
                return Err(EvalError::WidthOverflow(selected).into());
            }
            // Indices run most significant bit first, matching the bit order of
            // the register being written.
            let indices: Vec<i64> = if first >= second {
                (second..=first).rev().collect()
            } else {
                (first..=second).collect()
            };
            Ok(ResolvedTarget::Bits {
                name: id.name.clone(),
                indices,
            })
        }
        Expression::IndexedPartSelect {
            id,
            base,
            width,
            upward,
        } => {
            let span = indexed_select_width(width, state)?;
            // A write through an unknown base is ignored — the LRM says so and
            // iverilog leaves the target untouched, as for a write out of range.
            let Some(indices) = indexed_select_indices(&id.name, base, span, *upward, state)?
            else {
                return Ok(ResolvedTarget::Nowhere);
            };
            Ok(ResolvedTarget::Bits {
                name: id.name.clone(),
                indices,
            })
        }
        // `mem[i][3:1] = d;` and `a[i][j] = d;` — the word's address and, when
        // a bracket is left over, the bits inside it. Which brackets are
        // addresses is the *declaration's* to say, so the array is asked how
        // many dimensions it has and that many leading indices are taken.
        Expression::WordSelect {
            id,
            indices: brackets,
            select,
        } => {
            let Some(memory) = state.memory(&id.name) else {
                return Err(EvalError::NotAMemory(id.name.clone()).into());
            };
            let declared = memory.dimensions();
            let Some(split) = word_select_split(brackets.len(), select, declared) else {
                return Err(EvalError::ArrayDimensions {
                    name: id.name.clone(),
                    declared,
                    used: address_brackets(brackets.len(), select),
                }
                .into());
            };
            let mut address = Vec::with_capacity(declared);
            for bracket in &brackets[..split.leading] {
                match known_index(state, bracket)? {
                    Some(index) => address.push(index),
                    None => return Ok(ResolvedTarget::Nowhere),
                }
            }
            if !split.selects_within {
                // The last bracket is the innermost address rather than a
                // select inside the word: `a[i][j]` of a two-dimensional array.
                let WordSelectKind::Bit(last) = select else {
                    unreachable!("`word_select_split` only takes a plain index as an address")
                };
                match known_index(state, last)? {
                    Some(index) => address.push(index),
                    None => return Ok(ResolvedTarget::Nowhere),
                }
                return Ok(ResolvedTarget::Word {
                    name: id.name.clone(),
                    address,
                });
            }
            let indices = match select {
                WordSelectKind::Bit(bit) => match known_index(state, bit)? {
                    Some(bit) => vec![bit],
                    None => return Ok(ResolvedTarget::Nowhere),
                },
                WordSelectKind::Part(first, second) => {
                    let (Some(first), Some(second)) =
                        (known_index(state, first)?, known_index(state, second)?)
                    else {
                        return Ok(ResolvedTarget::Nowhere);
                    };
                    let selected = (first - second).unsigned_abs() as usize + 1;
                    if selected > MAX_SELECT_WIDTH {
                        return Err(EvalError::WidthOverflow(selected).into());
                    }
                    if first >= second {
                        (second..=first).rev().collect()
                    } else {
                        (first..=second).collect()
                    }
                }
                WordSelectKind::Indexed {
                    base,
                    width,
                    upward,
                } => {
                    let span = indexed_select_width(width, state)?;
                    match indexed_select_indices(&id.name, base, span, *upward, state)? {
                        Some(indices) => indices,
                        None => return Ok(ResolvedTarget::Nowhere),
                    }
                }
            };
            Ok(ResolvedTarget::WordBits {
                name: id.name.clone(),
                address,
                indices,
            })
        }
        // `{a, b, c} = v;` — each part resolved on its own, in source order,
        // which is most significant first.
        Expression::Concatenation(parts) => {
            let mut resolved = Vec::with_capacity(parts.len());
            for part in parts {
                resolved.push(resolve_target(state, part)?);
            }
            Ok(ResolvedTarget::Parts(resolved))
        }
        Expression::Parenthetical(inner) => resolve_target(state, inner),
        other => Err(SimulationError::UnsupportedTarget(
            other.to_contracted_string(),
        )),
    }
}

/// Writes `value` into whatever `target` names, reporting whether the stored
/// state actually moved. The value is resized to the width of the target the
/// way a Verilog assignment is: wider values lose their high bits, narrower
/// ones are zero extended — or sign extended, when the value being assigned is
/// a signed one.
pub fn drive(
    state: &mut StateStore,
    target: &Expression,
    value: &Register,
) -> Result<bool, SimulationError> {
    let target = resolve_target(state, target)?;
    drive_resolved(state, &target, value)
}

/// [`drive`] for a target whose bits have already been worked out.
///
/// This is the ordinary write every assignment goes through, so it is where
/// the precedence rule is enforced: a signal held by a `force` or a procedural
/// `assign` swallows the write outright rather than taking it and being
/// overwritten a moment later. Discarding it is what keeps it out of the
/// store's journal, and so out of the edges that wake blocks.
pub fn drive_resolved(
    state: &mut StateStore,
    target: &ResolvedTarget,
    value: &Register,
) -> Result<bool, SimulationError> {
    drive_at(state, target, value, DriveLevel::Procedural)
}

/// `value` as the type of `target` reads it.
///
/// An integer written into a `real` is converted to a double; a real written
/// into anything else is **rounded**, half away from zero — `i = 1.5;` is 2 and
/// `i = -1.5;` is -2, which is where an assignment differs from `$rtoi`, whose
/// truncation would give 1. Anything else is handed back untouched.
fn matched_to_target(state: &StateStore, target: &ResolvedTarget, value: &Register) -> Register {
    match (target.is_real(state), value.is_real()) {
        (true, false) => Register::from_f64(value.to_f64()),
        (false, true) => {
            // The *target's* width, not the real's sixty-four: a `reg [64:0]`
            // holds `2**64`, and converting into sixty-four bits first would
            // lose the bit that makes it that number (corpus `pr2913404`). A
            // target the store does not know is converted at the width a real
            // has, and the write then fails by name as it would have anyway.
            let width = match target.width(state) {
                SELF_DETERMINED => REAL_WIDTH,
                width => width,
            };
            Register::integer_from_f64(value.to_f64().round(), width)
        }
        _ => value.clone(),
    }
}

/// Which bits of `name` a drive stronger than `level` is holding.
///
/// Precedence is per *bit*, not per signal: `force bus[0] = 1;` holds one bit
/// and leaves every other one writable. A drive on the whole signal, or one
/// whose target cannot be resolved to bits, holds all of it.
enum Held {
    Nothing,
    Bits(Vec<i64>),
    Everything,
}

fn held_bits(
    state: &StateStore,
    name: &str,
    word: Option<&[i64]>,
    level: DriveLevel,
) -> Result<Held, SimulationError> {
    // The overwhelmingly common case is a design that forces nothing, and it
    // costs one length compare.
    if !state.has_drives() {
        return Ok(Held::Nothing);
    }
    let drives = state.drives();
    let mut bits: Vec<i64> = Vec::new();
    for drive in drives.iter() {
        if drive.level() <= level || !drive.covers(name) {
            continue;
        }
        if !held_by(
            &resolve_target(state, drive.target())?,
            name,
            word,
            &mut bits,
        ) {
            return Ok(Held::Everything);
        }
    }
    if bits.is_empty() {
        Ok(Held::Nothing)
    } else {
        Ok(Held::Bits(bits))
    }
}

/// Collects the bits of `name` that `target` holds, reporting `false` when it
/// holds all of it.
///
/// A concatenation is asked part by part, because only the parts that name
/// this signal say anything about it: `assign {a, b[1]} = e;` holds the whole
/// of `a` and one bit of `b`.
fn held_by(target: &ResolvedTarget, name: &str, word: Option<&[i64]>, bits: &mut Vec<i64>) -> bool {
    match target {
        ResolvedTarget::Bits {
            name: held,
            indices,
        } if held == name => {
            bits.extend(indices.iter().copied());
            true
        }
        ResolvedTarget::Bits { .. } | ResolvedTarget::Nowhere => true,
        // Asked per *part*, so a drive installed on a concatenation is judged
        // one signal — and one word — at a time.
        ResolvedTarget::Parts(parts) => parts.iter().all(|part| held_by(part, name, word, bits)),
        // A whole signal, a memory word or an event: nothing narrower to say,
        // so the write is refused outright.
        //
        // A name is not the whole of a memory target's identity, though:
        // `force array[2] = …` says nothing at all about `array[1]`, and
        // holding the array by its name alone makes every other word
        // unwritable for the rest of the run — so a released word never
        // reverts (corpus `array_lval_select4a`). This is the same rule the
        // driver lists already follow.
        other => other.name() != name || other.word_address() != word,
    }
}

/// [`drive_resolved`] for a write made *by* a drive, which lands only if
/// nothing stronger holds the signal.
pub fn drive_at(
    state: &mut StateStore,
    target: &ResolvedTarget,
    value: &Register,
    level: DriveLevel,
) -> Result<bool, SimulationError> {
    // A write through an index that is not a known number lands nowhere. The
    // LRM says it is ignored, exactly as a write out of range is, and iverilog
    // leaves the target untouched — so it returns before anything, a real
    // conversion included, looks at a target that names no bits.
    if *target == ResolvedTarget::Nowhere {
        return Ok(false);
    }
    // A real and an integer are converted into each other here, before the
    // value is resized, because resizing is what would destroy it: an integer
    // widened to sixty-four bits and then read as a double is a number nothing
    // wrote, and a double truncated to eight bits is not the value it denotes.
    // It has to happen while the value still carries its own signedness too —
    // `-1` in eight bits is -1.0 and not 255.0. It also has to happen *before*
    // a concatenation is split, so that `{a, b} = 2.5;` splits the integer 3
    // rather than the bits of a double.
    let converted;
    let value = if state.any_real() || value.is_real() {
        converted = matched_to_target(state, target, value);
        &converted
    } else {
        value
    };
    // A concatenation is then split before anything else looks at it: each part
    // is a target in its own right, with its own precedence and its own slice
    // of the value, most significant part first.
    if let ResolvedTarget::Parts(parts) = target {
        let total: usize = parts.iter().map(|part| part.width(state)).sum();
        let value = value.coerced(total);
        let codes = value.get_raw().to_vec();
        let mut offset = 0;
        let mut changed = false;
        for part in parts {
            let width = part.width(state);
            let slice = Register::from_bits(codes[offset..offset + width].to_vec());
            changed |= drive_at(state, part, &slice, level)?;
            offset += width;
        }
        return Ok(changed);
    }
    let held = held_bits(state, target.name(), target.word_address(), level)?;
    if matches!(held, Held::Everything) {
        return Ok(false);
    }
    match target {
        ResolvedTarget::Whole(id) => {
            let signal = state
                .signal_of(id)
                .ok_or_else(|| SimulationError::UnknownSignal(id.name.clone()))?;
            let (width, range) = (signal.width(), signal.range());
            let mut value = value.coerced(width);
            // A write over a partly forced signal is *masked*, not refused:
            // `force r[1] = 1; r = 4'b1100;` leaves `1110`, because only bit 1
            // is held. iverilog agrees, and it is the only reading that makes
            // a one-bit force mean one bit.
            if let Held::Bits(bits) = &held {
                let mut codes = value.get_raw().to_vec();
                for index in bits {
                    if let Some(position) = signal.bit_position(*index) {
                        codes[position] = signal.bit(*index);
                    }
                }
                value = Register::from_bits(codes);
            }
            if signal.register() == &value {
                return Ok(false);
            }
            state.write_ranged_by(id, value, range);
            Ok(true)
        }
        ResolvedTarget::Bits { name, indices } => {
            // Drop the held bits from the write rather than the whole write:
            // a `force bus[0]` says nothing about `bus[1]`.
            if let Held::Bits(bits) = &held {
                let kept: Vec<(usize, i64)> = indices
                    .iter()
                    .copied()
                    .enumerate()
                    .filter(|(_, index)| !bits.contains(index))
                    .collect();
                if kept.len() != indices.len() {
                    if kept.is_empty() {
                        return Ok(false);
                    }
                    let all = value.coerced(indices.len()).get_raw();
                    let codes: Vec<u8> = kept.iter().map(|(offset, _)| all[*offset]).collect();
                    let kept: Vec<i64> = kept.into_iter().map(|(_, index)| index).collect();
                    return drive_bits(state, name, &kept, &Register::from_bits(codes));
                }
            }
            drive_bits(state, name, indices, value)
        }
        ResolvedTarget::Word { name, address } => drive_word(state, name, address, value),
        ResolvedTarget::WordBits {
            name,
            address,
            indices,
        } => state
            .set_word_bits(name, address, indices, value)
            .ok_or_else(|| SimulationError::UnknownSignal(name.clone())),
        ResolvedTarget::Event(name) => {
            state.trigger_event(name);
            // A trigger moves no stored value, and saying otherwise would keep
            // the continuous-assignment fixpoint from ever settling. The wake
            // it causes comes from the trigger journal, not from this flag.
            Ok(false)
        }
        // Split above, before precedence was asked about.
        ResolvedTarget::Parts(_) => unreachable!("a concatenation is split first"),
        ResolvedTarget::Nowhere => unreachable!("a write to nowhere returns first"),
    }
}

/// Installs a procedural continuous drive — an `assign` or a `force` — and
/// applies it straight away.
///
/// The value lands here *before* the drive is recorded, which is what makes an
/// `assign` written while a `force` is in place do nothing visible: the
/// precedence rule is asked about the drives already installed, and the force
/// is one of them.
pub fn install_drive(
    state: &mut StateStore,
    target: &Expression,
    value: &Expression,
    level: DriveLevel,
) -> Result<(), SimulationError> {
    let resolved = resolve_target(state, target)?;
    // A write to nowhere has no bits to hold, so there is nothing for a drive
    // on it to do and nothing to record it under.
    if resolved == ResolvedTarget::Nowhere {
        return Err(SimulationError::UnsupportedTarget(
            target.to_contracted_string(),
        ));
    }
    // A concatenation holds every signal its parts name, which is what lets
    // `assign {a, b, c, d} = 4'h2;` be found by a write to any one of them.
    let names: Vec<String> = resolved
        .names()
        .into_iter()
        .map(|name| name.to_string())
        .collect();
    let evaluated = eval_sized(value, state, resolved.width(state))?;
    drive_at(state, &resolved, &evaluated, level)?;
    state.install_drive(Drive::new(names, target.clone(), value.clone(), level));
    Ok(())
}

/// Re-evaluates a drive and writes what it produces.
///
/// Called both when the drive is first installed and on every pass of the
/// continuous-assignment fixpoint, which is what makes a forced signal follow
/// its expression rather than freeze at the value it had when the `force` ran.
pub fn apply_drive(state: &mut StateStore, drive: &Drive) -> Result<bool, SimulationError> {
    let target = resolve_target(state, drive.target())?;
    let value = eval_sized(drive.value(), state, target.width(state))?;
    drive_at(state, &target, &value, drive.level())
}

/// `release v;` — drops the `force` on `v` and hands the signal back.
///
/// The driver resolves a released net again. A variable keeps the forced
/// value unless a procedural `assign` underneath takes over.
pub fn release_drive(state: &mut StateStore, target: &Expression) -> Result<(), SimulationError> {
    release_target(state, target).map(|_| ())
}

/// Reports whether a net now needs its continuous drivers re-evaluated.
pub(super) fn release_target(
    state: &mut StateStore,
    target: &Expression,
) -> Result<bool, SimulationError> {
    let resolved = resolve_target(state, target)?;
    let before = state.drive_count();
    remove_drives_over(state, &resolved, DriveLevel::Force)?;
    let net = floats_when_released(state, &resolved);
    if net && state.drive_count() == before {
        // No force covered these bits. Floating them would overwrite a
        // valid drive without invalidating its cached contribution.
        return Ok(false);
    }
    // A `release` puts nothing back. A **variable** therefore keeps the value
    // the force left it holding: nothing drives it, so nothing can say
    // otherwise. A **net** has no value of its own at all — only what its
    // drivers give it — so releasing one *floats* it, and `propagate` then
    // re-asserts every continuous driver in the same settle round, which
    // restores a driven net before anything can read the `z`. A net nothing
    // drives at all really is `z`, which is what iverilog 12.0 answers and
    // what leaving the forced value standing could not say (corpus
    // `pr1735836`).
    if net {
        let floating = Register::high_impedance(resolved.width(state));
        drive_at(state, &resolved, &floating, DriveLevel::Procedural)?;
    }
    if let Some(assign) = state.drive(resolved.name(), DriveLevel::Assign).cloned() {
        apply_drive(state, &assign)?;
    }
    Ok(net)
}

/// Whether releasing this target leaves it floating: it names a **net**, which
/// holds only what its drivers give it. A variable keeps what the force left.
fn floats_when_released(state: &StateStore, target: &ResolvedTarget) -> bool {
    match target {
        ResolvedTarget::Whole(_) | ResolvedTarget::Bits { .. } => state
            .get_signal(target.name())
            .is_some_and(crate::simulator::state_store::SignalState::is_net),
        _ => false,
    }
}

/// `deassign v;` — drops the procedural continuous assignment on `v`, leaving
/// the value it last produced in place.
pub fn deassign_drive(state: &mut StateStore, target: &Expression) -> Result<(), SimulationError> {
    let resolved = resolve_target(state, target)?;
    remove_drives_over(state, &resolved, DriveLevel::Assign)?;
    Ok(())
}

/// Takes off every drive of `level` on the target's signal whose bits the
/// target covers.
///
/// A drive is per **bit**, so two of them may hold different parts of one
/// vector at once — and a `release` or `deassign` of one has to leave the
/// other standing. `release bus[0]` over `force bus[0]` beside
/// `force bus[3:2]` takes only the first, where removing by signal name alone
/// took both and the `[3:2]` force silently vanished.
///
/// Releasing the *whole* signal takes every drive on it, whatever bits each
/// one held, which is what `release bus;` means.
fn remove_drives_over(
    state: &mut StateStore,
    target: &ResolvedTarget,
    level: DriveLevel,
) -> Result<(), SimulationError> {
    let released = target_bits(target);
    let drives = state.drives();
    let mut keep: Vec<bool> = Vec::with_capacity(drives.len());
    for drive in drives.iter() {
        if drive.level() != level || !released.iter().any(|(name, _)| drive.covers(name)) {
            keep.push(true);
            continue;
        }
        let held = resolve_target(state, drive.target())?;
        keep.push(!released_covers(&released, &target_bits(&held)));
    }
    state.retain_drives(&keep);
    Ok(())
}

/// A target flattened to the signals it names, each with the bits it selects —
/// or `None` where it names the whole of one.
///
/// A concatenation names several, which is what a `deassign {a, b, c, d};` has
/// to be compared bit for bit against the drive its matching `assign` put in.
fn target_bits(target: &ResolvedTarget) -> Vec<(&str, Option<&[i64]>)> {
    match target {
        ResolvedTarget::Bits { name, indices } => vec![(name, Some(indices.as_slice()))],
        ResolvedTarget::Nowhere => Vec::new(),
        ResolvedTarget::Parts(parts) => parts.iter().flat_map(target_bits).collect(),
        other => vec![(other.name(), None)],
    }
}

/// Whether a release names every bit a drive holds.
///
/// A release of part of a wider force leaves that force in place rather than
/// dropping bits it did not name. A drive on a *whole* signal has no bits to
/// compare, so any release naming that signal takes it.
fn released_covers(released: &[(&str, Option<&[i64]>)], held: &[(&str, Option<&[i64]>)]) -> bool {
    held.iter().all(|(name, bits)| {
        let named = released.iter().filter(|(other, _)| other == name);
        match bits {
            None => named.count() > 0,
            Some(bits) => bits.iter().all(|bit| {
                named
                    .clone()
                    .any(|(_, over)| over.is_none_or(|over| over.contains(bit)))
            }),
        }
    })
}

/// Writes one word of a memory. An address outside the declared range discards
/// the write, matching what an out-of-range bit select does.
fn drive_word(
    state: &mut StateStore,
    name: &str,
    address: &[i64],
    value: &Register,
) -> Result<bool, SimulationError> {
    state
        .set_word(name, address, value)
        .ok_or_else(|| SimulationError::UnknownSignal(name.to_string()))
}

/// A bit index on the left of an assignment has to be a constant, so anything
/// that does not evaluate to a plain number is a target this driver cannot use.
/// The index a select on the left of an assignment names, or `None` when it is
/// not a known number — which makes the write land nowhere rather than fail.
fn known_index(state: &StateStore, expr: &Expression) -> Result<Option<i64>, SimulationError> {
    Ok(select_index(&eval(expr, state)?)?)
}

fn drive_bits(
    state: &mut StateStore,
    name: &str,
    indices: &[i64],
    value: &Register,
) -> Result<bool, SimulationError> {
    let codes = value.coerced(indices.len()).get_raw();
    let signal = state
        .get_signal_mut(name)
        .ok_or_else(|| SimulationError::UnknownSignal(name.to_string()))?;
    let mut changed = false;
    for (&index, &code) in indices.iter().zip(codes.iter()) {
        changed |= signal.set_bit(index, code);
    }
    Ok(changed)
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::parsers::assignment::assignment_lhs;
    use crate::parsers::behavior::parse_block;

    /// A store holding each named signal at the width of its binary literal,
    /// declared over `(width - 1, 0)`.
    fn store_with(signals: &[(&str, &str)]) -> StateStore {
        let mut store = StateStore::new();
        for (name, bits) in signals {
            let register = Register::from_binary(bits);
            let range = (register.width() as i64 - 1, 0);
            store.set_ranged(*name, register, range);
        }
        store
    }

    fn block(source: &str) -> Vec<ProceduralStatements> {
        let (remaining, statements) = parse_block(source).expect("block should parse");
        assert!(remaining.trim().is_empty(), "unparsed input: {}", remaining);
        statements
    }

    /// Executes a `begin … end` body and commits its non-blocking updates,
    /// returning whether the commit moved anything.
    fn run(source: &str, store: &mut StateStore) -> Result<bool, SimulationError> {
        let statements = block(source);
        let pending = execute_statements(&statements, store, &mut TaskContext::new())?;
        commit_updates(pending, store)
    }

    fn value(store: &StateStore, name: &str) -> String {
        store.get(name).expect("signal should exist").to_binary()
    }

    #[test]
    fn test_non_blocking_assignments_swap() {
        // Both right hand sides are read before either write lands, so the two
        // signals genuinely exchange values.
        let mut store = store_with(&[("a", "1010"), ("b", "0101")]);
        assert!(run("begin a <= b; b <= a; end", &mut store).unwrap());

        assert_eq!(value(&store, "a"), "0101");
        assert_eq!(value(&store, "b"), "1010");
    }

    #[test]
    fn test_blocking_assignments_do_not_swap() {
        // `a = b` lands before `b = a` is evaluated, so `b` is copied back onto
        // itself and both end up holding the original `b`.
        let mut store = store_with(&[("a", "1010"), ("b", "0101")]);
        assert!(!run("begin a = b; b = a; end", &mut store).unwrap());

        assert_eq!(value(&store, "a"), "0101");
        assert_eq!(value(&store, "b"), "0101");
    }

    #[test]
    fn test_blocking_assignment_is_visible_to_later_statements() {
        let mut store = store_with(&[("a", "0000"), ("b", "0011"), ("c", "0000")]);
        run("begin a = b + 1; c = a + 1; end", &mut store).unwrap();

        assert_eq!(value(&store, "a"), "0100");
        assert_eq!(value(&store, "c"), "0101");
    }

    #[test]
    fn test_non_blocking_assignment_is_not_visible_to_later_statements() {
        // `c` reads the *old* `a`, because `a`'s update has not landed yet.
        let mut store = store_with(&[("a", "0000"), ("b", "0011"), ("c", "0000")]);
        let statements = block("begin a <= b + 1; c <= a + 1; end");
        let pending = execute_statements(&statements, &mut store, &mut TaskContext::new()).unwrap();

        // Nothing has moved until the updates are committed.
        assert_eq!(value(&store, "a"), "0000");
        assert_eq!(pending.len(), 2);
        assert_eq!(pending[0].target(), &ResolvedTarget::whole("a"));
        // The queued value is the raw right hand side; it is resized to the
        // target's width when the update lands.
        assert_eq!(pending[1].value().to_u128(), Some(1));

        commit_updates(pending, &mut store).unwrap();
        assert_eq!(value(&store, "a"), "0100");
        assert_eq!(value(&store, "c"), "0001");
    }

    #[test]
    fn test_last_non_blocking_write_to_a_signal_wins() {
        let mut store = store_with(&[("a", "0000"), ("b", "0011"), ("c", "0101")]);
        run("begin a <= b; a <= c; end", &mut store).unwrap();

        assert_eq!(value(&store, "a"), "0101");
    }

    #[test]
    fn test_commit_reports_no_change_when_state_does_not_move() {
        let mut store = store_with(&[("a", "0101"), ("b", "0101")]);
        assert!(!run("begin a <= b; end", &mut store).unwrap());
    }

    #[test]
    fn test_if_takes_the_then_branch() {
        let mut store = store_with(&[("sel", "1"), ("q", "0000"), ("b", "1111")]);
        run("begin if (sel) q = b; else q = 0; end", &mut store).unwrap();

        assert_eq!(value(&store, "q"), "1111");
    }

    #[test]
    fn test_if_with_unknown_condition_takes_the_else_branch() {
        // An `x` condition is false in Verilog, not an "unknown branch".
        let mut store = store_with(&[("sel", "x"), ("q", "0000"), ("b", "1111")]);
        run("begin if (sel) q = b; else q = 4'b0011; end", &mut store).unwrap();

        assert_eq!(value(&store, "q"), "0011");
    }

    #[test]
    fn test_if_with_unknown_condition_and_no_else_does_nothing() {
        let mut store = store_with(&[("sel", "x"), ("q", "0000"), ("b", "1111")]);
        run("begin if (sel) q = b; end", &mut store).unwrap();

        assert_eq!(value(&store, "q"), "0000");
    }

    #[test]
    fn test_if_condition_with_a_known_one_bit_is_true() {
        // `4'b1x00` is ambiguous but definitely non-zero, so it is true.
        let mut store = store_with(&[("sel", "1x00"), ("q", "0000"), ("b", "1111")]);
        run("begin if (sel) q = b; end", &mut store).unwrap();

        assert_eq!(value(&store, "q"), "1111");
    }

    #[test]
    fn test_nested_if() {
        let mut store = store_with(&[("a", "1"), ("b", "0"), ("q", "0000")]);
        run(
            r#"begin
                if (a) begin
                    if (b) q = 4'b0001;
                    else q = 4'b0010;
                end else begin
                    q = 4'b0100;
                end
            end"#,
            &mut store,
        )
        .unwrap();

        assert_eq!(value(&store, "q"), "0010");
    }

    #[test]
    fn test_else_if_chain() {
        let source = r#"begin
                if (a) q = 4'b0001;
                else if (b) q = 4'b0010;
                else if (c) q = 4'b0100;
                else q = 4'b1000;
            end"#;

        let mut store = store_with(&[("a", "0"), ("b", "0"), ("c", "1"), ("q", "0000")]);
        run(source, &mut store).unwrap();
        assert_eq!(value(&store, "q"), "0100");

        // Falling off the end of the chain reaches the final else.
        let mut store = store_with(&[("a", "0"), ("b", "0"), ("c", "0"), ("q", "0000")]);
        run(source, &mut store).unwrap();
        assert_eq!(value(&store, "q"), "1000");

        // An earlier arm wins over a later one that also matches.
        let mut store = store_with(&[("a", "1"), ("b", "1"), ("c", "1"), ("q", "0000")]);
        run(source, &mut store).unwrap();
        assert_eq!(value(&store, "q"), "0001");
    }

    #[test]
    fn test_case_matches_a_literal() {
        let mut store = store_with(&[("sel", "10"), ("q", "0000")]);
        run(
            r#"begin
                case (sel)
                    2'b00: q = 4'b0001;
                    2'b10: q = 4'b0010;
                    default: q = 4'b1111;
                endcase
            end"#,
            &mut store,
        )
        .unwrap();

        assert_eq!(value(&store, "q"), "0010");
    }

    #[test]
    fn test_case_falls_back_to_default() {
        let mut store = store_with(&[("sel", "11"), ("q", "0000")]);
        run(
            r#"begin
                case (sel)
                    2'b00: q = 4'b0001;
                    2'b10: q = 4'b0010;
                    default: q = 4'b1111;
                endcase
            end"#,
            &mut store,
        )
        .unwrap();

        assert_eq!(value(&store, "q"), "1111");
    }

    #[test]
    fn test_case_item_with_several_expressions() {
        let source = r#"begin
                case (sel)
                    2'b00, 2'b01, 2'b10: q = 4'b0011;
                    default: q = 4'b1111;
                endcase
            end"#;

        for bits in ["00", "01", "10"] {
            let mut store = store_with(&[("sel", bits), ("q", "0000")]);
            run(source, &mut store).unwrap();
            assert_eq!(value(&store, "q"), "0011", "sel = {}", bits);
        }

        let mut store = store_with(&[("sel", "11"), ("q", "0000")]);
        run(source, &mut store).unwrap();
        assert_eq!(value(&store, "q"), "1111");
    }

    #[test]
    fn test_case_with_no_match_and_no_default_is_a_no_op() {
        let mut store = store_with(&[("sel", "11"), ("q", "0000")]);
        run(
            r#"begin
                case (sel)
                    2'b00: q = 4'b0001;
                    2'b10: q = 4'b0010;
                endcase
            end"#,
            &mut store,
        )
        .unwrap();

        assert_eq!(value(&store, "q"), "0000");
    }

    #[test]
    fn test_case_subject_with_an_unknown_bit_matches_only_default() {
        // Plain `case` compares for *identity*, so an `x` bit matches only
        // another `x` — never the `0` of a known literal. iverilog 12.0 takes
        // the default arm for `case (3'bx11)` against a lone `3'b111` label.
        let mut store = store_with(&[("sel", "1x"), ("q", "0000")]);
        run(
            r#"begin
                case (sel)
                    2'b10: q = 4'b0010;
                    default: q = 4'b1111;
                endcase
            end"#,
            &mut store,
        )
        .unwrap();

        assert_eq!(value(&store, "q"), "1111");
    }

    /// A plain `case` compares with case equality, so an `x` label matches an
    /// `x` subject and a `z` label a `z` subject — and the two are still told
    /// apart. Measured against iverilog 12.0, which prints `1:x11`, `2:z11`,
    /// `3:def` and `4:def` for:
    ///
    /// ```text
    /// v = 3'bx11; case (v) 3'b000:…"1:000"; 3'bx11:…"1:x11"; default:…"1:def"; endcase
    /// v = 3'bz11; case (v) 3'bx11:…"2:x11"; 3'bz11:…"2:z11"; default:…"2:def"; endcase
    /// v = 3'bx11; case (v) 3'bz11:…"3:z11"; default:…"3:def"; endcase
    /// v = 3'bx11; case (v) 4'bxx11:…"4:4bxx11"; default:…"4:def"; endcase
    /// ```
    ///
    /// The fourth is the width rule: the subject is widened with a `0`, so
    /// `0x11` is not the `xx11` the label spells.
    #[test]
    fn test_case_labels_match_x_and_z_for_identity() {
        let arms = r#"begin
                case (sel)
                    3'b000: q = 4'b0000;
                    3'bx11: q = 4'b0001;
                    3'bz11: q = 4'b0010;
                    default: q = 4'b1111;
                endcase
            end"#;

        for (subject, expected) in [("x11", "0001"), ("z11", "0010"), ("011", "1111")] {
            let mut store = store_with(&[("sel", subject), ("q", "0000")]);
            run(arms, &mut store).unwrap();
            assert_eq!(value(&store, "q"), expected, "sel = {}", subject);
        }

        // A `z` label alone does not catch an `x` subject.
        let mut store = store_with(&[("sel", "x11"), ("q", "0000")]);
        run(
            r#"begin
                case (sel)
                    3'bz11: q = 4'b0010;
                    default: q = 4'b1111;
                endcase
            end"#,
            &mut store,
        )
        .unwrap();
        assert_eq!(value(&store, "q"), "1111");

        // A wider label is compared at the wider width, and the subject is
        // padded with a known `0` rather than with more unknown bits.
        let mut store = store_with(&[("sel", "x11"), ("q", "0000")]);
        run(
            r#"begin
                case (sel)
                    4'bxx11: q = 4'b0010;
                    default: q = 4'b1111;
                endcase
            end"#,
            &mut store,
        )
        .unwrap();
        assert_eq!(value(&store, "q"), "1111");
    }

    #[test]
    fn test_case_arm_can_queue_non_blocking_updates() {
        let mut store = store_with(&[("sel", "01"), ("a", "0000"), ("b", "1100")]);
        run(
            r#"begin
                case (sel)
                    2'b01: begin a <= b; b <= a; end
                    default: a <= 4'b1111;
                endcase
            end"#,
            &mut store,
        )
        .unwrap();

        assert_eq!(value(&store, "a"), "1100");
        assert_eq!(value(&store, "b"), "0000");
    }

    #[test]
    fn test_bit_and_part_select_targets() {
        let mut store = store_with(&[("q", "0000"), ("hi", "11")]);
        run("begin q[3:2] = hi; q[0] <= 1'b1; end", &mut store).unwrap();

        assert_eq!(value(&store, "q"), "1101");
    }

    #[test]
    fn test_deferred_select_writes_leave_undriven_bits_alone() {
        // Two non-blocking writes to disjoint slices of the same signal both
        // land, and the bit neither of them names keeps its old value.
        let mut store = store_with(&[("q", "0000")]);
        run("begin q[3:2] <= 2'b11; q[0] <= 1'b1; end", &mut store).unwrap();

        assert_eq!(value(&store, "q"), "1101");
    }

    #[test]
    fn test_delay_statement_is_unsupported() {
        let mut store = store_with(&[("a", "0000"), ("b", "1111")]);
        assert_eq!(
            run("begin a = b; #5; a = 4'b0001; end", &mut store),
            Err(SimulationError::Unsupported(
                "a delay inside a procedural block"
            ))
        );
        // The statements before the delay still ran.
        assert_eq!(value(&store, "a"), "1111");
    }

    #[test]
    fn test_assignment_delay_is_unsupported() {
        let mut store = store_with(&[("a", "0000"), ("b", "1111")]);
        assert_eq!(
            run("begin a = #5 b; end", &mut store),
            Err(SimulationError::Unsupported(
                "a delay inside a procedural block"
            ))
        );
        assert_eq!(
            run("begin #5 a = b; end", &mut store),
            Err(SimulationError::Unsupported(
                "a delay inside a procedural block"
            ))
        );
    }

    #[test]
    fn test_delay_nested_in_a_branch_is_unsupported() {
        let mut store = store_with(&[("sel", "1"), ("a", "0000")]);
        assert_eq!(
            run("begin if (sel) begin #5; end end", &mut store),
            Err(SimulationError::Unsupported(
                "a delay inside a procedural block"
            ))
        );
    }

    #[test]
    fn test_unknown_target_signal_is_an_error() {
        let mut store = store_with(&[("b", "1111")]);
        assert_eq!(
            run("begin nope = b; end", &mut store),
            Err(SimulationError::UnknownSignal("nope".to_string()))
        );
    }

    #[test]
    fn test_part_select_target_resolves_to_its_bit_indices() {
        let store = store_with(&[("q", "0000")]);
        let (_, target) = assignment_lhs("q[3:1]").unwrap();
        let resolved = resolve_target(&store, &target).unwrap();

        assert_eq!(
            resolved,
            ResolvedTarget::Bits {
                name: "q".to_string(),
                indices: vec![3, 2, 1],
            }
        );
        assert_eq!(resolved.name(), "q");
    }

    /// A part select naming an absurd number of bits is refused rather than
    /// allocated. The evaluator has always guarded this; the write path had
    /// not, so a design whose bounds came out wrong tried to build a vector of
    /// four billion indices and aborted the process.
    #[test]
    fn test_absurd_part_select_target_is_refused() {
        let state = store_with(&[("a", "1010")]);
        let target = assignment_lhs("a[1000000:0]")
            .expect("a part select should parse")
            .1;
        let error =
            resolve_target(&state, &target).expect_err("a million bits is not a target to build");
        assert!(
            matches!(error, SimulationError::Eval(EvalError::WidthOverflow(_))),
            "expected a width overflow, got {:?}",
            error
        );
    }
}
