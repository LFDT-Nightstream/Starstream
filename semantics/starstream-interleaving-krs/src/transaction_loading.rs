//! Replay the UTXO input loading projection of a transaction checkpoint.

use crate::{Phase, TransactionPhase, ValidStorage};
use k::builtin::{Bool, Int, KSequence, List, kequal, list};

k::sorts! {
    LoadingCheckpoint;
    LoadingStep: k::KItem;
    LoadingResult;
}

#[k::constructors(sort = LoadingCheckpoint, result = k::KResult, internal)]
pub enum Checkpoint {
    #[k::syntax(
        "#loadingCheckpoint({phase}, {next_token}, {declared_tokens}, {input_storage}, {loaded_methods})"
    )]
    State {
        phase: TransactionPhase,
        next_token: Int,
        declared_tokens: Int,
        input_storage: List<List<Int>>,
        loaded_methods: List<List<List<Int>>>,
    },
}

#[k::constructors(sort = LoadingStep, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#loadUtxoInput({checkpoint}, {storage})")]
    SetStorage {
        checkpoint: LoadingCheckpoint,
        storage: List<Int>,
    },
    #[k::syntax("#preloadUtxoMethod({checkpoint}, {method})")]
    Preload {
        checkpoint: LoadingCheckpoint,
        method: List<Int>,
    },
    #[k::syntax(
        "#beginLoadedTransaction({checkpoint}, {declared_resource_ids}, {declared_script}, {declared_arguments}, {resource_ids}, {script}, {arguments})"
    )]
    Begin {
        checkpoint: LoadingCheckpoint,
        declared_resource_ids: List<Int>,
        declared_script: List<Int>,
        declared_arguments: List<Int>,
        resource_ids: List<Int>,
        script: List<Int>,
        arguments: List<Int>,
    },
}

#[k::constructors(sort = LoadingResult, result = k::KResult, internal)]
pub enum Outcome {
    #[k::syntax("#loadingPending")]
    Pending(),
    #[k::syntax("#loadingAdvanced({phase}, {loaded_methods}, {pending_resources})")]
    Advanced {
        phase: TransactionPhase,
        loaded_methods: List<List<List<Int>>>,
        pending_resources: List<Int>,
    },
    #[k::syntax("#loadingDisabled")]
    Disabled(),
}

#[k::configuration]
pub struct TransactionLoading {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: LoadingResult,
}

impl TransactionLoading {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] step: LoadingStep) -> Self {
        Self {
            k: k::k![step],
            result: Outcome::Pending(),
        }
    }
}

k::rules! {
    for TransactionLoading;
    apply_loading_step: { k: [step], result: Outcome::Pending() }
        => { k: [], result: Apply(step) }
        where step: LoadingStep;
}

#[k::end(finished)]
pub fn advanced(
    k::cells! { result: k::configuration::Cell(Outcome::Advanced(_, _, _)), .. }: TransactionLoading,
) {
}

#[k::end(finished)]
pub fn disabled(
    k::cells! { result: k::configuration::Cell(Outcome::Disabled()), .. }: TransactionLoading,
) {
}

#[k::function(total)]
fn Apply(step: k::Term<LoadingStep>) -> k::Term<LoadingResult>;

k::equations! {
    for Apply;

    #[k::requires(LastInputHasAbi(loaded)
        && MatchesNextStorage(inputs, list::size(loaded), storage) && ValidStorage(storage))]
    set_storage: (Step::SetStorage(Checkpoint::State(Phase::Loading(), 0, _, inputs, loaded),
        storage)) =>
        Outcome::Advanced(Phase::Loading(),
            list::concat(loaded, list::item(list::empty())), [0, 0, 0, 0]);

    #[k::requires(list::size(last) < 255)]
    preload_method: (Step::Preload(Checkpoint::State(Phase::Loading(), 0, _, _,
        [prior @ .., last]), method)) =>
        Outcome::Advanced(Phase::Loading(),
            list::concat(prior, list::item(list::concat(last, list::item(method)))), [0, 0, 0, 0]);

    #[k::requires(LastInputHasAbi(loaded) && list::size(loaded) == list::size(inputs)
        && tokens == declared_tokens && ValidStorage(arguments)
        && ValidEntryResources(resource_ids, list::size(loaded), tokens)
        && kequal::eq(resource_ids, declared_resource_ids)
        && kequal::eq(script, declared_script) && kequal::eq(arguments, declared_arguments))]
    begin_execution: (Step::Begin(Checkpoint::State(Phase::Loading(), tokens, declared_tokens,
        inputs, loaded), declared_resource_ids, declared_script, declared_arguments, resource_ids,
        script, arguments)) =>
        Outcome::Advanced(Phase::Running(), loaded, resource_ids);

    #[k::equation(owise)]
    disabled_step: (_) => Outcome::Disabled();
}

// The loading projection stores each slot's ordered methods. The corresponding
// enabled-method set is nonempty exactly when that list is nonempty, including duplicates.
#[k::function(total)]
fn LastInputHasAbi(loaded: k::Term<List<List<List<Int>>>>) -> k::Term<Bool>;

k::equations! {
    for LastInputHasAbi;
    no_inputs_loaded: ([]) => true;
    last_input: ([_, .., methods]) => list::size(methods) > 0;
    first_input: ([methods]) => list::size(methods) > 0;
}

#[k::function(total)]
fn MatchesNextStorage(
    inputs: k::Term<List<List<Int>>>,
    index: k::Term<Int>,
    storage: k::Term<List<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for MatchesNextStorage;
    at_index: ([expected, ..], 0, storage) => kequal::eq(expected, storage);
    #[k::requires(index > 0)]
    following_input: ([_, rest @ ..], index, storage) => MatchesNextStorage(rest, index - 1, storage);
    #[k::equation(owise)]
    no_input_at_index: (_, _, _) => false;
}

#[k::function(total)]
fn ValidEntryResources(
    ids: k::Term<List<Int>>,
    next_utxo: k::Term<Int>,
    next_token: k::Term<Int>,
) -> k::Term<Bool> {
    list::size(ids) == 4 && CheckEntrySlots(ids, next_utxo, next_token, false)
}

#[k::function(total)]
fn CheckEntrySlots(
    ids: k::Term<List<Int>>,
    next_utxo: k::Term<Int>,
    next_token: k::Term<Int>,
    seen_zero: k::Term<Bool>,
) -> k::Term<Bool>;

k::equations! {
    for CheckEntrySlots;
    entry_slots_done: ([], _, _, _) => true;
    entry_slot_empty: ([0, rest @ ..], next_utxo, next_token, _) =>
        CheckEntrySlots(rest, next_utxo, next_token, true);
    #[k::requires(word != 0 && !seen_zero && ValidEntrySlot(word, next_utxo, next_token))]
    entry_slot_bound: ([word, rest @ ..], next_utxo, next_token, seen_zero) =>
        CheckEntrySlots(rest, next_utxo, next_token, false);
    #[k::equation(owise)]
    entry_slot_invalid: (_, _, _, _) => false;
}

#[k::function(total)]
fn ValidEntrySlot(
    word: k::Term<Int>,
    next_utxo: k::Term<Int>,
    next_token: k::Term<Int>,
) -> k::Term<Bool> {
    if word < 0 || word > 4_294_967_295 {
        false
    } else if word % 4 == 1 {
        word / 4 < next_utxo
    } else if word % 4 == 2 {
        word / 4 < next_token
    } else {
        false
    }
}
