//! Prepare ordered guest inputs and assemble the transaction from surviving handles.

use crate::lookup::ResolveSnapshotOutput;
use crate::reference::ValidDigest;
use crate::snapshot::{Origin, Output, OutputSnapshot};
pub use crate::transaction::{Event, TransactionEvent};
use crate::{OutputRef, ReadResult, Result as Lookup};
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, Set, kequal, list, map, set, string};

k::sorts! {
    ClientRequest: k::KItem;
    ClientStep: k::KItem;
    InputRequest;
    LoadedInput;
    HydratedInput;
    ObservedOutput;
    GuestOutcome;
    ClientResult;
    InputBinding;
    CallParam;
    CallArg;
}

#[k::constructors(sort = CallParam, result = k::KResult)]
pub enum Param {
    #[k::syntax("valueParam")]
    Value(),
    #[k::syntax("utxoParam")]
    Utxo(),
    #[k::syntax("tokenParam")]
    Token(),
}

#[k::constructors(sort = CallArg, result = k::KResult)]
pub enum Arg {
    #[k::syntax("valueArg")]
    Value(),
    #[k::syntax("utxoArg({reference})")]
    Utxo { reference: OutputRef },
}

#[k::constructors(sort = ClientRequest, result = k::KResult)]
pub enum Operation {
    #[k::syntax("prepare({inputs})")]
    Prepare { inputs: List<InputRequest> },
    #[k::syntax("assemble({inputs}, {outcome})")]
    Assemble { inputs: List<HydratedInput>, outcome: GuestOutcome },
    #[k::syntax("validateCallArguments({params}, {args})")]
    ValidateCallArguments { params: List<CallParam>, args: List<CallArg> },
}

#[k::constructors(sort = InputRequest, result = k::KResult)]
pub enum Expected {
    #[k::syntax("expectInput({reference}, {contract}, {instance})")]
    Input {
        reference: OutputRef,
        contract: Bytes,
        instance: string::String,
    },
}

#[k::constructors(sort = LoadedInput, result = k::KResult, internal)]
pub enum Loaded {
    #[k::syntax("#loadedInput({reference}, {snapshot})")]
    Loaded { reference: OutputRef, snapshot: OutputSnapshot },
}

#[k::constructors(sort = HydratedInput, result = k::KResult)]
pub enum Hydrated {
    #[k::syntax("hydratedInput({reference}, {handle}, {snapshot})")]
    Hydrated { reference: OutputRef, handle: Int, snapshot: OutputSnapshot },
}

#[k::constructors(sort = ObservedOutput, result = k::KResult)]
pub enum Observed {
    #[k::syntax("observedOutput({handle}, {snapshot})")]
    Observed { handle: Int, snapshot: OutputSnapshot },
}

#[k::constructors(sort = GuestOutcome, result = k::KResult)]
pub enum Guest {
    #[k::syntax("guestReturned({outputs}, {events})")]
    Returned { outputs: List<ObservedOutput>, events: List<TransactionEvent> },
    #[k::syntax("guestTrapped({kind})")]
    Trapped { kind: string::String },
}

#[k::constructors(sort = ClientResult, result = k::KResult, internal)]
pub enum Client {
    #[k::syntax("#clientPending")]
    Pending(),
    #[k::syntax("#preparedInputs({inputs})")]
    Prepared { inputs: List<LoadedInput> },
    #[k::syntax("#assembledTransaction({inputs}, {outputs}, {events}, {required_signers})")]
    Assembled {
        inputs: List<OutputRef>,
        outputs: List<OutputSnapshot>,
        events: List<TransactionEvent>,
        required_signers: Set<Int>,
    },
    #[k::syntax("#clientObservedTrap({kind})")]
    Trapped { kind: string::String },
    #[k::syntax("#callArgumentsValid")]
    CallArgumentsValid(),
    #[k::syntax("#clientRejected({reason})")]
    Rejected { reason: string::String },
}

#[k::constructors(sort = InputBinding, result = k::KResult)]
enum Binding {
    #[k::syntax("#inputBinding({index}, {snapshot})")]
    Bound { index: Int, snapshot: OutputSnapshot },
}

#[k::constructors(sort = ClientStep, result = k::KResult)]
enum Step {
    #[k::syntax("#planHydration({pending}, {loaded})")]
    Plan { pending: List<InputRequest>, loaded: List<LoadedInput> },
    #[k::syntax("#verifyHydration({expected}, {found})")]
    Verify { expected: InputRequest, found: ReadResult },
    #[k::syntax("#checkRequiredSignerIds({pending})")]
    CheckSigners { pending: List<Int> },
    #[k::syntax("#bindHydratedInputs({pending})")]
    Bind { pending: List<HydratedInput> },
    #[k::syntax("#collectSurvivors({pending}, {events})")]
    Collect { pending: List<ObservedOutput>, events: List<TransactionEvent> },
    #[k::syntax("#continueInput({handle}, {source}, {snapshot})")]
    Continue { handle: Int, source: InputBinding, snapshot: OutputSnapshot },
    #[k::syntax("#checkCallArguments({params}, {args}, {seen})")]
    CheckCallArgs { params: List<CallParam>, args: List<CallArg>, seen: Set<OutputRef> },
}

#[k::configuration]
pub struct LedgerClient {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub genesis: List<OutputSnapshot>,
    #[k::cell]
    pub transactions: Map<Bytes, List<OutputSnapshot>>,
    #[k::cell]
    pub references: List<OutputRef>,
    #[k::cell]
    pub bindings: Map<Int, InputBinding>,
    #[k::cell]
    pub survivors: Set<Int>,
    #[k::cell]
    pub outputs: List<OutputSnapshot>,
    #[k::cell(name = "requiredSigners")]
    pub required_signers: List<Int>,
    #[k::cell]
    pub result: ClientResult,
}

impl LedgerClient {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: ClientRequest,
        #[k::config_var(name = "GENESIS", default = [])] genesis: List<OutputSnapshot>,
        #[k::config_var(name = "TRANSACTIONS", default = map::empty())] transactions: Map<Bytes, List<OutputSnapshot>>,
        #[k::config_var(name = "REQUIRED_SIGNERS", default = [])] required_signers: List<Int>,
    ) -> Self {
        Self {
            k: k::k![request],
            genesis,
            transactions,
            references: [],
            bindings: map::empty(),
            survivors: set::empty(),
            outputs: [],
            required_signers,
            result: Client::Pending(),
        }
    }
}

k::rules! {
    for LedgerClient;

    begin_preparation: {
        k: [Operation::Prepare(inputs)],
    } => { k: [Step::Plan(inputs, [])] };

    #[k::requires(ValidDigest(contract))]
    load_next_input: {
        k: [Step::Plan([Expected::Input(reference, contract, instance), rest @ ..], loaded)],
        genesis, transactions,
    } => {
        k: [
            Step::Verify(Expected::Input(reference, contract, instance),
                ResolveSnapshotOutput(reference, genesis, transactions)),
            Step::Plan(rest, loaded),
        ],
    };

    #[k::requires(!ValidDigest(contract))]
    reject_expected_contract: {
        k: [Step::Plan([Expected::Input(_, contract, _), ..], _)], result: _,
    } => { k: [], result: Client::Rejected("invalid-contract-digest") };

    #[k::requires(IdentityMatches(snapshot, contract, instance))]
    accept_snapshot: {
        k: [Step::Verify(Expected::Input(reference, contract, instance), Lookup::Output(snapshot)),
            Step::Plan(rest, loaded)],
    } => { k: [Step::Plan(rest, list::concat(loaded, list::item(Loaded::Loaded(reference, snapshot))))] };

    #[k::requires(!IdentityMatches(snapshot, contract, instance))]
    reject_snapshot_identity: {
        k: [Step::Verify(Expected::Input(_, contract, instance), Lookup::Output(snapshot)), Step::Plan(_, _)],
        result: _,
    } => { k: [], result: Client::Rejected("input-resource-mismatch") };

    reject_missing_input: {
        k: [Step::Verify(_, Lookup::Rejected(reason)), Step::Plan(_, _)], result: _,
    } => { k: [], result: Client::Rejected(reason) };

    publish_hydration_plan: {
        k: [Step::Plan([], loaded)], result: _,
    } => { k: [], result: Client::Prepared(loaded) };

    report_guest_trap: {
        k: [Operation::Assemble(_, Guest::Trapped(kind))], result: _,
    } => { k: [], result: Client::Trapped(kind) };

    begin_assembly: {
        k: [Operation::Assemble(inputs, Guest::Returned(outputs, events))], required_signers,
    } => { k: [Step::CheckSigners(required_signers), Step::Bind(inputs), Step::Collect(outputs, events)] };

    #[k::requires(ValidSignerId(signer))]
    check_required_signer_id: {
        k: [Step::CheckSigners([signer, rest @ ..]), ..],
    } => { k: [Step::CheckSigners(rest), ..] };

    #[k::requires(!ValidSignerId(signer))]
    reject_invalid_required_signer: {
        k: [Step::CheckSigners([signer, ..]), Step::Bind(_), Step::Collect(_, _)], result: _,
    } => { k: [], result: Client::Rejected("invalid-required-signer") };

    all_required_signers_checked: {
        k: [Step::CheckSigners([]), ..],
    } => { k: [..] };

    #[k::requires(!map::in_keys(handle, bindings))]
    bind_input_position: {
        k: [Step::Bind([Hydrated::Hydrated(reference, handle, snapshot), rest @ ..]), ..],
        references, bindings,
    } => {
        k: [Step::Bind(rest), ..],
        references: list::concat(references, list::item(reference)),
        bindings: map::update(bindings, handle, Binding::Bound(list::size(references), snapshot)),
    };

    #[k::requires(map::in_keys(handle, bindings))]
    reject_duplicate_input_handle: {
        k: [Step::Bind([Hydrated::Hydrated(_, handle, _), ..]), Step::Collect(_, _)], bindings, result: _,
    } => { k: [], result: Client::Rejected("input-handle-duplicate") };

    all_inputs_bound: {
        k: [Step::Bind([]), ..],
    } => { k: [..] };

    #[k::requires(set::contains(handle, survivors))]
    reject_duplicate_output_handle: {
        k: [Step::Collect([Observed::Observed(handle, _), ..], _)], survivors, result: _,
    } => { k: [], result: Client::Rejected("output-handle-duplicate") };

    #[k::requires(!set::contains(handle, survivors) && !map::in_keys(handle, bindings))]
    record_new_output: {
        k: [Step::Collect([Observed::Observed(handle, Output::Snapshot(artifact, instance, methods, storage, modules, _)), rest @ ..], events)],
        bindings, survivors, outputs,
    } => {
        k: [Step::Collect(rest, events)],
        survivors: set::union(survivors, set::item(handle)),
        outputs: list::concat(outputs, list::item(Output::Snapshot(artifact, instance, methods, storage, modules, Origin::New()))),
    };

    #[k::requires(!set::contains(handle, survivors) && map::in_keys(handle, bindings))]
    identify_continuation: {
        k: [Step::Collect([Observed::Observed(handle, snapshot), rest @ ..], events)],
        bindings, survivors,
    } => {
        k: [Step::Continue(handle, map::get(bindings, handle), snapshot), Step::Collect(rest, events)],
    };

    #[k::requires(IdentityMatches(original, artifact, instance))]
    record_continuing_output: {
        k: [Step::Continue(handle, Binding::Bound(index, original), Output::Snapshot(artifact, instance, methods, storage, modules, _)), ..],
        survivors, outputs,
    } => {
        k: [..],
        survivors: set::union(survivors, set::item(handle)),
        outputs: list::concat(outputs, list::item(Output::Snapshot(artifact, instance, methods, storage, modules, Origin::Continued(index)))),
    };

    #[k::requires(!IdentityMatches(original, artifact, instance))]
    reject_continuation_identity: {
        k: [Step::Continue(_, Binding::Bound(_, original), Output::Snapshot(artifact, instance, _, _, _, _)), Step::Collect(_, _)],
        result: _,
    } => { k: [], result: Client::Rejected("output-resource-mismatch") };

    finish_transaction: {
        k: [Step::Collect([], events)], references, outputs, required_signers, result: _,
    } => { k: [], result: Client::Assembled(references, outputs, events, set::from_list(required_signers)) };

    begin_validate_call_arguments: {
        k: [Operation::ValidateCallArguments(params, args)],
    } => { k: [Step::CheckCallArgs(params, args, set::empty())] };

    accept_call_arguments: {
        k: [Step::CheckCallArgs([], [], _)], result: _,
    } => { k: [], result: Client::CallArgumentsValid() };

    reject_extra_call_argument: {
        k: [Step::CheckCallArgs([], [_, ..], _)], result: _,
    } => { k: [], result: Client::Rejected("argument-length-mismatch") };

    reject_missing_call_argument: {
        k: [Step::CheckCallArgs([_, ..], [], _)], result: _,
    } => { k: [], result: Client::Rejected("argument-length-mismatch") };

    accept_value_call_argument: {
        k: [Step::CheckCallArgs([Param::Value(), p_rest @ ..], [Arg::Value(), a_rest @ ..], seen)],
    } => { k: [Step::CheckCallArgs(p_rest, a_rest, seen)] };

    reject_value_for_utxo_parameter: {
        k: [Step::CheckCallArgs([Param::Utxo(), ..], [Arg::Value(), ..], _)], result: _,
    } => { k: [], result: Client::Rejected("parameter-takes-utxo") };

    reject_value_for_token_parameter: {
        k: [Step::CheckCallArgs([Param::Token(), ..], [Arg::Value(), ..], _)], result: _,
    } => { k: [], result: Client::Rejected("parameter-takes-token") };

    reject_utxo_for_value_parameter: {
        k: [Step::CheckCallArgs([Param::Value(), ..], [Arg::Utxo(_), ..], _)], result: _,
    } => { k: [], result: Client::Rejected("parameter-rejects-utxo") };

    reject_utxo_for_token_parameter: {
        k: [Step::CheckCallArgs([Param::Token(), ..], [Arg::Utxo(_), ..], _)], result: _,
    } => { k: [], result: Client::Rejected("parameter-rejects-utxo") };

    #[k::requires(!set::contains(reference, seen))]
    accept_utxo_call_argument: {
        k: [Step::CheckCallArgs([Param::Utxo(), p_rest @ ..], [Arg::Utxo(reference), a_rest @ ..], seen)],
    } => { k: [Step::CheckCallArgs(p_rest, a_rest, set::union(seen, set::item(reference)))] };

    #[k::requires(set::contains(reference, seen))]
    reject_duplicate_utxo_call_argument: {
        k: [Step::CheckCallArgs([Param::Utxo(), ..], [Arg::Utxo(reference), ..], seen)], result: _,
    } => { k: [], result: Client::Rejected("duplicate-input-reference") };
}

#[k::function(total)]
fn ValidSignerId(signer: k::Term<Int>) -> k::Term<Bool> {
    signer >= 0 && signer <= 18_446_744_073_709_551_615
}

#[k::function(total)]
fn IdentityMatches(
    snapshot: k::Term<OutputSnapshot>,
    contract: k::Term<Bytes>,
    instance: k::Term<string::String>,
) -> k::Term<Bool>;

k::equations! {
    for IdentityMatches;
    match_snapshot_identity: (Output::Snapshot(actual_contract, actual_instance, _, _, _, _), contract, instance) =>
        kequal::eq(actual_contract, contract) && string::eq(actual_instance, instance);
}

#[k::end(finished)]
pub fn prepared(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Client::Prepared(_)), .. }: LedgerClient,
) {}

#[k::end(finished)]
pub fn assembled(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Client::Assembled(_, _, _, _)), .. }: LedgerClient,
) {}

#[k::end(finished)]
pub fn trapped(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Client::Trapped(_)), .. }: LedgerClient,
) {}

#[k::end(finished)]
pub fn call_arguments_valid(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Client::CallArgumentsValid()), .. }: LedgerClient,
) {}

#[k::end(refused)]
pub fn rejected(
    reason: k::Term<string::String>,
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Client::Rejected(reason)), .. }: LedgerClient,
) -> k::Term<string::String> {
    reason
}
