//! Starstream's rules across the runs of a PGL transaction proof.
//!
//! A transaction is one run for each WASM instance, each a coroutine, and one run of the
//! interleaving. ProtogaLattice compresses the runs in one argument. Its verifier
//! (`CreateVerifier::verify`) checks each run's claim against the run's trusted program and
//! initial state (`ClaimChecks`), then the argument over the runs in order, and only then returns
//! the claims. The rules here read those verified claims, so they run on the same call path as
//! the proof system's checks ([`verify`], [`verify_pieces`]):
//!
//! | check | whose |
//! |---|---|
//! | each run's claim: `z_0`, `z_n`, a closed carry, its segments in its steps, timestamp and root, then the argument | the proof system's, Lean's `ClaimChecks`, `CompressSetup.game` and `V1LaneFinalKnowledge` |
//! | a linked create's WASM runs are a coordinator and then a UTXO | Starstream's |
//! | a WASM run ends terminal and not trapped | Starstream's (`is_terminal() && !trapped`) |
//! | no two WASM runs claim one coroutine | Starstream's |
//! | the interleaving starts at the verifier's state for the proof's method dictionary | Starstream's (`initial_state(methods)`) |
//! | the interleaving ends a finished transaction | Starstream's (`TerminalClaim::Transaction`) |
//! | the interleaving's IO words are the commitment of the statement and the WASM runs' roots | Starstream's ([`transaction_commitment`]) |
//!
//! The runs share one value: each WASM run's final `comm_chain`, its trace commitment, enters
//! the transaction commitment by its coroutine, and the interleaving's final IO words must equal
//! that commitment. No state, memory root or timestamp of one run enters another. The rules read
//! only the states each claim gives, which `ClaimChecks` binds to the run's `z_0` and `z_n` and
//! the argument to the run (Lean's `attests_or_collision`). A run's prefix is a valid run of
//! fewer segments, so its claim and the argument hold. Its final state is not terminal, and a
//! WASM run's terminal check or the interleaving's finish refuses it.

use pgl_runs::Fq;
use pgl_runs::live::{
    CreateVerifier, LiveError, LiveProof, PiecewiseProof, RunStart, VerifiedRun, VerifiedRuns,
    VerifyTimings,
};
use starstream_interleaving_prover::{CoroutineId, TraceCommitments, transaction_commitment};
use starstream_interleaving_spec::TransactionStatement;

/// Why Starstream's rules refuse verified runs, the first that applies, in this order. A run's
/// index counts the WASM runs from 0, then the interleaving.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum TransactionReject {
    /// A linked create's WASM runs are not a coordinator followed by a UTXO.
    Roles,
    /// Run `run`'s state has a word count other than its circuit's names, or lacks a word that a
    /// check reads.
    State { run: usize },
    /// WASM run `run` does not end terminal and untrapped.
    Unfinished { run: usize },
    /// WASM run `run` claims a coroutine that an earlier one claims, or one that does not pack.
    Coroutine { run: usize },
    /// The interleaving does not start at the verifier's state.
    Start,
    /// The interleaving does not end a finished transaction: an empty call stack, a
    /// coordinator's turn, no instance on the stack, the phase `Finished`.
    Finish,
    /// The statement and the roots have no commitment (`transaction_commitment` refuses).
    Statement,
    /// The interleaving's final IO words are not the commitment of the statement and the roots.
    Commitment,
}

/// Why a transaction proof was refused: the proof system refused a run's claim or the argument,
/// or the verified runs break Starstream's rules.
#[derive(Debug)]
pub(crate) enum VerifyError {
    Proof(LiveError),
    Transaction(TransactionReject),
}

impl std::fmt::Display for VerifyError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Proof(error) => error.fmt(f),
            Self::Transaction(reject) => write!(f, "Transaction({reject:?})"),
        }
    }
}

impl std::error::Error for VerifyError {}

impl From<TransactionReject> for VerifyError {
    fn from(reject: TransactionReject) -> Self {
        Self::Transaction(reject)
    }
}

/// Accept a joint proof of the WASM runs, in proof order with their coroutines and trusted
/// starts, and the interleaving under `statement` and a method dictionary of `methods` entries:
/// the proof system's checks, then Starstream's.
pub(super) fn verify(
    verifier: &CreateVerifier,
    statement: &TransactionStatement,
    methods: usize,
    wasm: &[(CoroutineId, RunStart)],
    interleaving: &RunStart,
    proof: &LiveProof,
) -> Result<VerifyTimings, VerifyError> {
    let starts = starts(wasm);
    let runs = verifier
        .verify(&starts, interleaving, proof)
        .map_err(VerifyError::Proof)?;
    accept(statement, methods, wasm, &runs)
}

/// Accept a linked create, as [`verify`] does, after checking the roles of its WASM runs.
pub(super) fn verify_pieces(
    verifier: &CreateVerifier,
    statement: &TransactionStatement,
    methods: usize,
    wasm: &[(CoroutineId, RunStart)],
    interleaving: &RunStart,
    proof: &PiecewiseProof,
) -> Result<VerifyTimings, VerifyError> {
    let coroutines: Vec<CoroutineId> = wasm.iter().map(|(coroutine, _)| *coroutine).collect();
    check_roles(&coroutines)?;
    let starts = starts(wasm);
    let runs = verifier
        .verify_pieces(&starts, interleaving, proof)
        .map_err(VerifyError::Proof)?;
    accept(statement, methods, wasm, &runs)
}

/// A linked create proves the coordinator and then a UTXO, as the ledger orders them.
pub(super) fn check_roles(coroutines: &[CoroutineId]) -> Result<(), VerifyError> {
    match coroutines {
        [a @ CoroutineId::Coord(_), b @ CoroutineId::Utxo(_)]
            if a.checked_encoded().is_some() && b.checked_encoded().is_some() =>
        {
            Ok(())
        }
        _ => Err(TransactionReject::Roles.into()),
    }
}

fn starts(wasm: &[(CoroutineId, RunStart)]) -> Vec<RunStart> {
    wasm.iter().map(|(_, start)| start.clone()).collect()
}

fn accept(
    statement: &TransactionStatement,
    methods: usize,
    wasm: &[(CoroutineId, RunStart)],
    runs: &VerifiedRuns<'_>,
) -> Result<VerifyTimings, VerifyError> {
    let coroutines = wasm.iter().map(|(coroutine, _)| *coroutine);
    let wasm: Vec<(CoroutineId, Run<'_>)> =
        coroutines.zip(runs.wasm().iter().map(Run::of)).collect();
    check(statement, methods, &wasm, Run::of(runs.interleaving()))?;
    Ok(runs.timings().clone())
}

/// What the rules read of a verified run: the trusted circuit's state names, the trusted
/// initial state and the verified final state.
#[derive(Clone, Copy)]
struct Run<'a> {
    names: &'a [String],
    initial: &'a [Fq],
    last: &'a [Fq],
}

impl<'a> Run<'a> {
    fn of(run: &VerifiedRun<'a>) -> Self {
        Self {
            names: run.names(),
            initial: run.initial(),
            last: &run.claim().final_state,
        }
    }

    fn first(&self, run: usize) -> Result<State<'a>, TransactionReject> {
        State::new(self.names, self.initial, run)
    }

    fn last(&self, run: usize) -> Result<State<'a>, TransactionReject> {
        State::new(self.names, self.last, run)
    }
}

/// Starstream's checks across the runs, in order: each WASM run's final state terminal and
/// untrapped and its coroutine once; the interleaving's initial state the verifier's for a method
/// dictionary of `methods` entries and its final state a finished transaction; the
/// interleaving's IO words the commitment of the statement and each WASM run's final
/// `comm_chain` by its coroutine.
fn check(
    statement: &TransactionStatement,
    methods: usize,
    wasm: &[(CoroutineId, Run<'_>)],
    interleaving: Run<'_>,
) -> Result<(), TransactionReject> {
    let mut roots = TraceCommitments::new();
    for (run, (coroutine, states)) in wasm.iter().enumerate() {
        let last = states.last(run)?;
        let zero = [
            "COL_HOST_FRAME_DEPTH",
            "COL_HOST_AWAITING",
            "COL_HOST_SUSPEND_PENDING",
            "COL_OBJECT_ACTIVE",
            "COL_HOST_EVENTS_REMAINING",
            "COL_HOST_EVENT_SLOT_CURSOR",
            "COL_TRAPPED",
        ];
        let finished = last.word("COL_ACTIVATION_FINISHED")? == Fq::ONE;
        let idle = zero
            .iter()
            .map(|name| last.word(name))
            .collect::<Result<Vec<_>, _>>()?
            .iter()
            .all(|&word| word == Fq::ZERO);
        if !(finished && idle) {
            return Err(TransactionReject::Unfinished { run });
        }
        let packed = coroutine
            .checked_encoded()
            .ok_or(TransactionReject::Coroutine { run })?;
        let root = last.words("COL_COMM_CHAIN")?.map(Fq::get);
        if roots.insert(packed, root).is_some() {
            return Err(TransactionReject::Coroutine { run });
        }
    }
    let at = wasm.len();
    let first = interleaving.first(at)?;
    let starts = first
        .names
        .iter()
        .zip(first.words)
        .all(|(name, &word)| initial_word(name, methods) == Some(word));
    if !starts {
        return Err(TransactionReject::Start);
    }
    let last = interleaving.last(at)?;
    let curr = last.word("COL_CURR")?.get();
    let coordinator = u32::try_from(curr).is_ok_and(|packed| {
        matches!(
            CoroutineId::from_packed(packed),
            Some(CoroutineId::Coord(_))
        )
    });
    let finished = last.word("COL_CALL_SP")? == Fq::ZERO
        && coordinator
        && last.word("COL_INSTANCE_DEPTH")? == Fq::ZERO
        && last.word("COL_TX_PHASE")? == Fq::reduce(FINISHED);
    if !finished {
        return Err(TransactionReject::Finish);
    }
    let commitment =
        transaction_commitment(statement, &roots).map_err(|_| TransactionReject::Statement)?;
    if last.words("COL_IO")?.map(Fq::get) != commitment {
        return Err(TransactionReject::Commitment);
    }
    Ok(())
}

/// `TxPhase::Finished`.
const FINISHED: u64 = 2;

/// `initial_state(methods)`'s word of the carried column `name`, for a method dictionary of
/// `methods` entries: the dictionary length; the transaction context `Coord(0)` has the turn,
/// executing, with an empty call stack, the last input's ABI read and the coordinator cursor and
/// next id at `Coord(1)`; every other word 0. A column it does not name has no value.
fn initial_word(name: &str, methods: usize) -> Option<Fq> {
    let family = name.split('[').next().unwrap_or(name);
    match family {
        "COL_METHOD_DICTIONARY_LEN" => Some(Fq::reduce(methods as u64)),
        "COL_LAST_INPUT_HAS_ABI" | "COL_NEXT_COORD_ID" | "COL_COORD_CURSOR" => Some(Fq::ONE),
        "COL_CURR"
        | "COL_CURR_PHASE"
        | "COL_CALL_SP"
        | "COL_INSTANCE_DEPTH"
        | "COL_EFFECT_HEAD"
        | "COL_EFFECT_DEPTH"
        | "COL_EFFECT_ARENA_LEN"
        | "COL_NEXT_TOKEN_ID"
        | "COL_NEXT_UTXO_ID"
        | "COL_TX_PHASE"
        | "COL_ABI_READ_REMAINING"
        | "COL_ABI_READ_ORDINAL"
        | "COL_OUTPUT_CURSOR"
        | "COL_IO"
        | "COL_PENDING_RESOURCES"
        | "COL_PENDING_VALUE"
        | "COL_PENDING_METHOD" => Some(Fq::ZERO),
        _ => None,
    }
}

/// One of a run's states, a word for each of the trusted circuit's names.
struct State<'a> {
    names: &'a [String],
    words: &'a [Fq],
    run: usize,
}

impl<'a> State<'a> {
    fn new(names: &'a [String], words: &'a [Fq], run: usize) -> Result<Self, TransactionReject> {
        if words.len() != names.len() {
            return Err(TransactionReject::State { run });
        }
        Ok(Self { names, words, run })
    }

    fn word(&self, name: &str) -> Result<Fq, TransactionReject> {
        self.names
            .iter()
            .position(|n| n == name)
            .map(|k| self.words[k])
            .ok_or(TransactionReject::State { run: self.run })
    }

    /// The four words `name[0]` to `name[3]`.
    fn words(&self, name: &str) -> Result<[Fq; 4], TransactionReject> {
        let word = |i: usize| self.word(&format!("{name}[{i}]"));
        Ok([word(0)?, word(1)?, word(2)?, word(3)?])
    }
}

#[cfg(test)]
mod tests;

#[cfg(test)]
mod fixtures;
