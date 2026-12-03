//! Replay the ordered UTXO portion of post-execution finalization.

use crate::{Phase, TransactionPhase};
use k::builtin::{Bool, Int, KSequence, List, Map, String, kequal, list};

k::sorts! {
    AllocatedUtxo;
    UtxoGetter;
    UtxoScanStart: k::KItem;
    UtxoScanObservation;
    UtxoScanResult;
}

#[k::constructors(sort = UtxoGetter, result = k::KResult, internal)]
pub enum Getter {
    #[k::syntax("#absentUtxoGetter")]
    Absent(),
    #[k::syntax("#observedUtxoGetter({storage})")]
    Storage { storage: Map<String, Int> },
}

#[k::constructors(sort = AllocatedUtxo, result = k::KResult, internal)]
pub enum Allocation {
    #[k::syntax("#allocatedLiveUtxo({slot}, {checkpoint}, {methods}, {getter})")]
    Live {
        slot: Int,
        checkpoint: Map<String, Int>,
        methods: List<String>,
        getter: UtxoGetter,
    },
    #[k::syntax("#allocatedConsumedUtxo({slot}, {getter})")]
    Consumed { slot: Int, getter: UtxoGetter },
}

#[k::constructors(sort = UtxoScanStart, result = k::KResult, internal)]
pub enum Start {
    #[k::syntax(
        "#utxoScan({phase}, {call_stack_empty}, {abi_read_remaining}, {output_cursor}, {next_utxo_id}, {allocations})"
    )]
    Scan {
        phase: TransactionPhase,
        call_stack_empty: Bool,
        abi_read_remaining: Int,
        output_cursor: Int,
        next_utxo_id: Int,
        allocations: List<AllocatedUtxo>,
    },
}

#[k::constructors(sort = UtxoScanObservation, result = k::KResult, internal)]
pub enum Observation {
    #[k::syntax("#finalizedUtxoStorage({slot}, {storage})")]
    GetStorage {
        slot: Int,
        storage: Map<String, Int>,
    },
    #[k::syntax("#finalizedUtxoAbi({slot}, {method})")]
    ReadAbi { slot: Int, method: String },
    #[k::syntax("#skippedConsumedUtxo({slot})")]
    SkipConsumed { slot: Int },
}

#[k::constructors(sort = UtxoScanResult, result = k::KResult, internal)]
pub enum Outcome {
    #[k::syntax("#utxoScanPending")]
    Pending(),
    #[k::syntax("#utxoScanAdvanced({output_cursor}, {observations})")]
    Advanced {
        output_cursor: Int,
        observations: List<UtxoScanObservation>,
    },
    #[k::syntax("#utxoScanDisabled")]
    Disabled(),
    #[k::syntax("#utxoScanMethodlessLive")]
    MethodlessLive(),
}

#[k::configuration]
pub struct UtxoScan {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: UtxoScanResult,
}

impl UtxoScan {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] start: UtxoScanStart) -> Self {
        Self {
            k: k::k![start],
            result: Outcome::Pending(),
        }
    }
}

k::rules! {
    for UtxoScan;

    replay_utxo_finalization: { k: [start], result: Outcome::Pending() }
        => { k: [], result: ScanFrom(start) }
        where start: UtxoScanStart;
}

#[k::end(finished)]
pub fn scan_advanced(
    k::cells! { result: k::configuration::Cell(Outcome::Advanced(_, _)), .. }: UtxoScan,
) {
}

#[k::end(finished)]
pub fn scan_disabled(
    k::cells! { result: k::configuration::Cell(Outcome::Disabled()), .. }: UtxoScan,
) {
}

#[k::end(finished)]
pub fn scan_methodless_live(
    k::cells! { result: k::configuration::Cell(Outcome::MethodlessLive()), .. }: UtxoScan,
) {
}

#[k::function(total)]
fn ScanFrom(start: k::Term<UtxoScanStart>) -> k::Term<UtxoScanResult>;

k::equations! {
    for ScanFrom;

    #[k::requires(cursor >= 0 && cursor + list::size(allocations) == next_utxo)]
    ready: (Start::Scan(Phase::Running(), true, 0, cursor, next_utxo, allocations)) =>
        ScanSlots(allocations, cursor, list::empty());
    #[k::equation(owise)]
    not_ready: (_) => Outcome::Disabled();
}

#[k::function(total)]
fn ScanSlots(
    allocations: k::Term<List<AllocatedUtxo>>,
    cursor: k::Term<Int>,
    observations: k::Term<List<UtxoScanObservation>>,
) -> k::Term<UtxoScanResult>;

k::equations! {
    for ScanSlots;

    finished: ([], cursor, observations) => Outcome::Advanced(cursor, observations);

    #[k::requires(slot == cursor && list::size(methods) > 0 && kequal::eq(checkpoint, storage))]
    read_live: ([Allocation::Live(slot, checkpoint, methods, Getter::Storage(storage)), allocations @ ..], cursor, observations) =>
        ScanSlots(allocations, cursor + 1,
            list::concat(observations, list::concat(list::item(Observation::GetStorage(slot, storage)), AbiReads(slot, methods))));
    #[k::requires(slot == cursor)]
    skip_consumed: ([Allocation::Consumed(slot, Getter::Absent()), allocations @ ..], cursor, observations) =>
        ScanSlots(allocations, cursor + 1,
            list::concat(observations, list::item(Observation::SkipConsumed(slot))));
    #[k::requires(slot == cursor && list::size(methods) == 0)]
    methodless: ([Allocation::Live(slot, _, methods, _), ..], cursor, _) => Outcome::MethodlessLive();
    #[k::equation(owise)]
    invalid_getter: (_, _, _) => Outcome::Disabled();
}

#[k::function(total)]
fn AbiReads(
    slot: k::Term<Int>,
    methods: k::Term<List<String>>,
) -> k::Term<List<UtxoScanObservation>>;

k::equations! {
    for AbiReads;

    end_of_abi: (_, []) => list::empty();
}

#[k::equation]
fn next_abi_method(
    slot: k::Term<Int>,
    method: k::Term<String>,
    methods: k::Term<List>,
    k::term![AbiReads(slot, [method, methods @ ..])]: k::Term<List>,
) -> k::Term<List> {
    list::concat(
        list::item(Observation::ReadAbi(slot, method)),
        AbiReads(slot, methods),
    )
}
