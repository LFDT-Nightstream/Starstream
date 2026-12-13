//! Apply one UTXO output action at a transaction finalization checkpoint.

use crate::{Phase, TransactionPhase, ValidStorage};
use k::builtin::{Bool, Int, KSequence, List, kequal, list};

k::sorts! {
    OutputCheckpoint;
    ScannedUtxo;
    StatementOutput;
    AbiReadBinding;
    OutputAction: k::KItem;
    OutputActionResult;
}

#[k::constructors(sort = ScannedUtxo, result = k::KResult, internal)]
pub enum Utxo {
    #[k::syntax("#liveScanSlot({abi_count})")]
    Live { abi_count: Int },
    #[k::syntax("#consumedScanSlot")]
    Consumed(),
    #[k::syntax("#unavailableScanSlot")]
    Unavailable(),
}

#[k::constructors(sort = StatementOutput, result = k::KResult, internal)]
pub enum Declared {
    #[k::syntax("#absentStatementOutput")]
    Absent(),
    #[k::syntax("#statementOutput({slot}, {storage}, {methods})")]
    Output {
        slot: Int,
        storage: List<Int>,
        methods: List<List<Int>>,
    },
}

#[k::constructors(sort = AbiReadBinding, result = k::KResult, internal)]
pub enum Abi {
    #[k::syntax("#absentAbiMethod")]
    Absent(),
    #[k::syntax("#boundAbiMethod({method})")]
    Method { method: List<Int> },
}

#[k::constructors(sort = OutputCheckpoint, result = k::KResult, internal)]
pub enum Checkpoint {
    #[k::syntax(
        "#utxoOutputCheckpoint({phase}, {stack_empty}, {cursor}, {next_utxo}, {outputs_seen}, {remaining}, {ordinal})"
    )]
    Before {
        phase: TransactionPhase,
        stack_empty: Bool,
        cursor: Int,
        next_utxo: Int,
        outputs_seen: Int,
        remaining: Int,
        ordinal: Int,
    },
}

#[k::constructors(sort = OutputAction, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#getUtxoOutput({checkpoint}, {slot}, {declaration}, {storage})")]
    Get {
        checkpoint: OutputCheckpoint,
        slot: ScannedUtxo,
        declaration: StatementOutput,
        storage: List<Int>,
    },
    #[k::syntax("#skipUtxoOutput({checkpoint}, {slot})")]
    Skip {
        checkpoint: OutputCheckpoint,
        slot: ScannedUtxo,
    },
    #[k::syntax("#readUtxoOutputAbi({checkpoint}, {registered}, {declared}, {method})")]
    Read {
        checkpoint: OutputCheckpoint,
        registered: AbiReadBinding,
        declared: AbiReadBinding,
        method: List<Int>,
    },
}

#[k::constructors(sort = OutputActionResult, result = k::KResult, internal)]
pub enum Outcome {
    #[k::syntax("#outputActionPending")]
    Pending(),
    #[k::syntax("#outputActionAdvanced({cursor}, {outputs_seen}, {remaining}, {ordinal})")]
    Advanced {
        cursor: Int,
        outputs_seen: Int,
        remaining: Int,
        ordinal: Int,
    },
    #[k::syntax("#outputActionDisabled")]
    Disabled(),
}

#[k::configuration]
pub struct UtxoOutputAction {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: OutputActionResult,
}

impl UtxoOutputAction {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] step: OutputAction) -> Self {
        Self {
            k: k::k![step],
            result: Outcome::Pending(),
        }
    }
}

k::rules! {
    for UtxoOutputAction;
    apply_output_action: { k: [step], result: Outcome::Pending() } => { k: [], result: Apply(step) }
        where step: OutputAction;
}

#[k::end(finished)]
pub fn advanced(
    k::cells! { result: k::configuration::Cell(Outcome::Advanced(_, _, _, _)), .. }: UtxoOutputAction,
) {
}

#[k::end(finished)]
pub fn disabled(
    k::cells! { result: k::configuration::Cell(Outcome::Disabled()), .. }: UtxoOutputAction,
) {
}

#[k::function(total)]
fn Apply(step: k::Term<OutputAction>) -> k::Term<OutputActionResult>;

k::equations! {
    for Apply;

    // At the output boundary Return has already consumed an empty ABI.
    // Reject inconsistent injected checkpoints even if the statement agrees.
    #[k::requires(count > 0 && cursor < next_utxo && declared_slot == cursor && ValidStorage(storage)
        && kequal::eq(storage, declared_storage) && list::size(methods) == count)]
    get_storage: (Step::Get(Checkpoint::Before(Phase::Running(), true, cursor, next_utxo, seen, 0, _),
        Utxo::Live(count), Declared::Output(declared_slot, declared_storage, methods), storage)) =>
        Outcome::Advanced(cursor + 1, seen + 1, count, 0);

    #[k::requires(cursor < next_utxo)]
    skip_consumed: (Step::Skip(Checkpoint::Before(Phase::Running(), true, cursor, next_utxo, seen, 0, ordinal),
        Utxo::Consumed())) => Outcome::Advanced(cursor + 1, seen, 0, ordinal);

    #[k::requires(remaining > 0 && kequal::eq(registered, method) && kequal::eq(declared, method))]
    read_abi: (Step::Read(Checkpoint::Before(Phase::Running(), _, cursor, _, seen, remaining, ordinal),
        Abi::Method(registered), Abi::Method(declared), method)) =>
        Outcome::Advanced(cursor, seen, remaining - 1, ordinal + 1);

    #[k::equation(owise)]
    rejected_action: (_) => Outcome::Disabled();
}
