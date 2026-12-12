//! Schedule ordered process-local histories into execution and transaction traces.

use k::builtin::{Bool, Int, KSequence, List, Map, Set, String, list, map, set};

k::sorts! {
    CoordinatorEvent;
    CoordinatorProcess;
    CoordinatorCallers;
    CoordinatorEffectScope;
    CoordinatorPendingEffect;
    CoordinatorSchedulerInput: k::KItem;
    CoordinatorSchedulerTask: k::KItem;
    CoordinatorSchedulerError;
    CoordinatorSchedulerResult;
    SchedulerStorageKind;
    SchedulerResources;
    SchedulerHandle;
    SchedulerEntry;
    SchedulerInputMethods;
    SchedulerInputUtxo;
    SchedulerOutputUtxo;
    SchedulerInputToken;
    SchedulerOutputToken;
    SchedulerStatement;
}

#[k::constructors(sort = CoordinatorEvent, result = k::KResult, internal)]
pub enum Event {
    #[k::syntax("#schedulerEnterCall({resources}, {method}, {arguments})")]
    EnterCall {
        resources: SchedulerResources,
        method: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerCallCoordinator({resources}, {script}, {arguments})")]
    CallCoordinator {
        resources: SchedulerResources,
        script: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerReturn({result})")]
    Return { result: List<Int> },
    #[k::syntax("#schedulerReceiveCallResult({result})")]
    ReceiveCallResult { result: List<Int> },
    #[k::syntax("#schedulerPushEffectScope({frame_id})")]
    PushEffectHandlerFrame { frame_id: Int },
    #[k::syntax("#schedulerAddEffect({effect})")]
    AddEffectHandler { effect: String },
    #[k::syntax("#schedulerPopEffectScope")]
    PopEffectHandlerFrame(),
    #[k::syntax("#schedulerRaiseEffect({effect}, {arguments})")]
    RaiseEffect {
        effect: String,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerEnterEffect({frame_id}, {effect}, {arguments})")]
    EnterEffectHandler {
        frame_id: Int,
        effect: String,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerExitEffect({result})")]
    ExitEffectHandler { result: List<Int> },
    #[k::syntax("#schedulerResumeEffect({result})")]
    ResumeEffect { result: List<Int> },
    #[k::syntax("#schedulerAssertSignedBy({key})")]
    AssertSignedBy { key: Int },
    #[k::syntax("#schedulerHasMethod({resource}, {method}, {present})")]
    HasMethod {
        resource: Int,
        method: List<Int>,
        present: Bool,
    },
    #[k::syntax("#schedulerBeginExecution({resource_ids}, {script}, {arguments})")]
    BeginExecution {
        resource_ids: List<Int>,
        script: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerSkipEffectHandler")]
    SkipEffectHandler(),
    #[k::syntax("#schedulerFinalizeCoordinator")]
    FinalizeCoordinator(),
    #[k::syntax("#schedulerFinishTransaction")]
    FinishTransaction(),
    #[k::syntax("#schedulerSetStorage({kind}, {storage}, {entry_handle})")]
    SetStorage {
        kind: SchedulerStorageKind,
        storage: List<Int>,
        entry_handle: Int,
    },
    #[k::syntax("#schedulerPreloadMethod({method})")]
    PreloadMethod { method: List<Int> },
    #[k::syntax("#schedulerNewUtxo({constructor}, {arguments})")]
    NewUtxo {
        constructor: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerEnterConstructor({constructor}, {arguments})")]
    EnterConstructor {
        constructor: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerMint({constructor}, {arguments})")]
    Mint {
        constructor: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerEnterMint({constructor}, {arguments}, {interface})")]
    EnterMint {
        constructor: List<Int>,
        arguments: List<Int>,
        interface: Int,
    },
    #[k::syntax("#schedulerReceiveResource({resource})")]
    ReceiveNewResourceHandle { resource: Int },
    #[k::syntax("#schedulerCallMethod({resource}, {method}, {arguments})")]
    CallMethod {
        resource: Int,
        method: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerAttach({token}, {destination})")]
    Attach { token: Int, destination: Int },
    #[k::syntax("#schedulerEnterAttach({interface}, {destination})")]
    EnterAttach { interface: Int, destination: Int },
    #[k::syntax("#schedulerUpcast({source}, {result})")]
    Upcast { source: Int, result: Int },
    #[k::syntax("#schedulerYieldBegin")]
    YieldBegin(),
    #[k::syntax("#schedulerRegisterMethod({method})")]
    RegisterMethod { method: List<Int> },
    #[k::syntax("#schedulerGetStorage({storage})")]
    GetStorage { storage: List<Int> },
    #[k::syntax("#schedulerGetTokenStorage({interface}, {storage})")]
    GetTokenStorage { interface: Int, storage: List<Int> },
    #[k::syntax("#schedulerReadAbi({method})")]
    ReadAbi { method: List<Int> },
    #[k::syntax("#schedulerSkipConsumed")]
    SkipConsumed(),
}

#[k::constructors(sort = SchedulerStorageKind, result = k::KResult, internal)]
pub enum StorageKind {
    #[k::syntax("#schedulerUtxoStorage")]
    Utxo(),
    #[k::syntax("#schedulerTokenStorage({interface})")]
    Token { interface: Int },
}

#[k::constructors(sort = SchedulerResources, result = k::KResult, internal)]
pub enum Resources {
    #[k::syntax("#schedulerResources({kinds}, {handles})")]
    Args { kinds: Int, handles: List<Int> },
}

#[k::constructors(sort = SchedulerHandle, result = k::KResult, internal)]
pub enum Handle {
    #[k::syntax("#schedulerHandle({holder}, {resource})")]
    Key { holder: Int, resource: Int },
}

#[k::constructors(sort = SchedulerEntry, result = k::KResult, internal)]
pub enum Entry {
    #[k::syntax("#schedulerStatementEntry({resource_ids}, {script}, {arguments})")]
    Entry {
        resource_ids: List<Int>,
        script: List<Int>,
        arguments: List<Int>,
    },
}

#[k::constructors(sort = SchedulerInputMethods, result = k::KResult, internal)]
pub enum InputMethods {
    #[k::syntax("#schedulerInputMethods({selectors})")]
    Methods { selectors: List<List<Int>> },
}

#[k::constructors(sort = SchedulerInputUtxo, result = k::KResult, internal)]
pub enum InputUtxo {
    #[k::syntax("#schedulerStatementInput({storage}, {methods})")]
    InputUtxo {
        storage: List<Int>,
        methods: List<List<Int>>,
    },
}

#[k::constructors(sort = SchedulerOutputUtxo, result = k::KResult, internal)]
pub enum OutputUtxo {
    #[k::syntax("#schedulerStatementOutput({utxo}, {storage}, {methods})")]
    OutputUtxo {
        utxo: Int,
        storage: List<Int>,
        methods: List<List<Int>>,
    },
}

#[k::constructors(sort = SchedulerInputToken, result = k::KResult, internal)]
pub enum InputToken {
    #[k::syntax("#schedulerStatementInputToken({owner}, {storage})")]
    InputToken { owner: Int, storage: List<Int> },
}

#[k::constructors(sort = SchedulerOutputToken, result = k::KResult, internal)]
pub enum OutputToken {
    #[k::syntax("#schedulerStatementOutputToken({token}, {owner}, {storage})")]
    OutputToken {
        token: Int,
        owner: Int,
        storage: List<Int>,
    },
}

#[k::constructors(sort = SchedulerStatement, result = k::KResult, internal)]
pub enum Statement {
    #[k::syntax(
        "#schedulerStatement({entry}, {inputs}, {outputs}, {input_tokens}, {output_tokens}, {signers})"
    )]
    Statement {
        entry: SchedulerEntry,
        inputs: List<SchedulerInputUtxo>,
        outputs: List<SchedulerOutputUtxo>,
        input_tokens: List<SchedulerInputToken>,
        output_tokens: List<SchedulerOutputToken>,
        signers: List<Int>,
    },
}

#[k::constructors(sort = CoordinatorProcess, result = k::KResult, internal)]
pub enum Process {
    #[k::syntax("#schedulerProcess({events})")]
    History { events: List<CoordinatorEvent> },
}

#[k::constructors(sort = CoordinatorCallers, result = k::KResult, internal)]
pub enum Callers {
    #[k::syntax("#schedulerNoCaller")]
    Empty(),
    #[k::syntax("#schedulerCaller({process}, {rest})")]
    Calling {
        process: Int,
        rest: CoordinatorCallers,
    },
}

#[k::constructors(sort = CoordinatorEffectScope, result = k::KResult, internal)]
pub enum Scope {
    #[k::syntax("#schedulerScope({parent}, {owner}, {effects})")]
    Frame {
        parent: Int,
        owner: Int,
        effects: Set<String>,
    },
}

#[k::constructors(sort = CoordinatorPendingEffect, result = k::KResult, internal)]
pub enum Pending {
    #[k::syntax("#schedulerNoPendingEffect")]
    Empty(),
    #[k::syntax("#schedulerPendingEffect({raiser}, {saved_head}, {rest})")]
    Raised {
        raiser: Int,
        saved_head: Int,
        rest: CoordinatorPendingEffect,
    },
}

#[k::constructors(sort = CoordinatorSchedulerInput, result = k::KResult, internal)]
pub enum Request {
    #[k::syntax("#scheduleTransaction({processes}, {input_methods}, {input_token_owners})")]
    ScheduleTransaction {
        processes: List<CoordinatorProcess>,
        input_methods: List<SchedulerInputMethods>,
        input_token_owners: List<Int>,
    },
    #[k::syntax("#scheduleExecution({processes})")]
    ScheduleExecution { processes: List<CoordinatorProcess> },
}

#[k::constructors(sort = CoordinatorSchedulerTask, result = k::KResult, internal)]
pub enum Task {
    #[k::syntax("#schedulerEntry({event})")]
    Entry { event: CoordinatorEvent },
    #[k::syntax("#schedulerInvalidEntry")]
    InvalidEntry(),
    #[k::syntax("#schedulerRead")]
    Read(),
    #[k::syntax("#schedulerLocalEnd")]
    LocalEnd(),
    #[k::syntax("#schedulerFetched({event}, {index})")]
    Fetched { event: CoordinatorEvent, index: Int },
    #[k::syntax("#schedulerDispatch({event}, {index})")]
    Dispatch { event: CoordinatorEvent, index: Int },
    #[k::syntax("#schedulerWithHead({event})")]
    WithHead { event: CoordinatorEvent },
    #[k::syntax("#schedulerRejectFlat({index})")]
    RejectFlat { index: Int },
    #[k::syntax("#schedulerUseScope({event}, {scope})")]
    UseScope {
        event: CoordinatorEvent,
        scope: CoordinatorEffectScope,
    },
    #[k::syntax("#schedulerSearchEffect({effect})")]
    SearchEffect { effect: String },
    #[k::syntax("#schedulerSearchScope({effect}, {scope})")]
    SearchScope {
        effect: String,
        scope: CoordinatorEffectScope,
    },
    #[k::syntax("#schedulerCheckTails({process}, {execution_size})")]
    CheckTails { process: Int, execution_size: Int },
    #[k::syntax("#schedulerCheckTail({process}, {size}, {execution_size})")]
    CheckTail {
        process: Int,
        size: Int,
        execution_size: Int,
    },
    #[k::syntax("#schedulerFinalize({process}, {execution_size})")]
    Finalize { process: Int, execution_size: Int },
    #[k::syntax("#schedulerFinish")]
    Finish(),
    #[k::syntax("#schedulerLoadInputs({method_lists})")]
    LoadInputs {
        method_lists: List<SchedulerInputMethods>,
    },
    #[k::syntax("#schedulerRequireUtxo({event}, {methods}, {rest})")]
    RequireUtxo {
        event: CoordinatorEvent,
        methods: List<List<Int>>,
        rest: List<SchedulerInputMethods>,
    },
    #[k::syntax("#schedulerMissingLoad")]
    MissingLoad(),
    #[k::syntax("#schedulerEmitPreloads({methods}, {rest})")]
    EmitPreloads {
        methods: List<List<Int>>,
        rest: List<SchedulerInputMethods>,
    },
    #[k::syntax("#schedulerLoadTokens")]
    LoadTokens(),
    #[k::syntax("#schedulerInspectToken({event})")]
    InspectToken { event: CoordinatorEvent },
    #[k::syntax("#schedulerInputsDone")]
    InputsDone(),
    #[k::syntax("#schedulerBindResource({holder}, {handle}, {target}, {next})")]
    BindResource {
        holder: Int,
        handle: Int,
        target: Int,
        next: CoordinatorSchedulerTask,
    },
    #[k::syntax("#schedulerBindInputHandle({holder}, {handle}, {target}, {next})")]
    BindInputHandle {
        holder: Int,
        handle: Int,
        target: Int,
        next: CoordinatorSchedulerTask,
    },
    #[k::syntax("#schedulerBindEntryLanes({kinds}, {handles}, {ids}, {method}, {arguments})")]
    BindEntryLanes {
        kinds: Int,
        handles: List<Int>,
        ids: List<Int>,
        method: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax(
        "#schedulerStepEntryLane({kind}, {handle}, {next_kinds}, {rest}, {ids}, {method}, {arguments})"
    )]
    StepEntryLane {
        kind: Int,
        handle: Int,
        next_kinds: Int,
        rest: List<Int>,
        ids: List<Int>,
        method: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax(
        "#schedulerResolveEntrySlot({kind}, {handle}, {target}, {next_kinds}, {rest}, {ids}, {method}, {arguments})"
    )]
    ResolveEntrySlot {
        kind: Int,
        handle: Int,
        target: Int,
        next_kinds: Int,
        rest: List<Int>,
        ids: List<Int>,
        method: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#schedulerCheckCallResources({resources}, {incoming})")]
    CheckCallResources {
        resources: SchedulerResources,
        incoming: SchedulerResources,
    },
    #[k::syntax("#schedulerBindCallLanes({kinds}, {handles}, {in_handles})")]
    BindCallLanes {
        kinds: Int,
        handles: List<Int>,
        in_handles: List<Int>,
    },
    #[k::syntax(
        "#schedulerStepCallLane({kind}, {handle}, {in_handle}, {next_kinds}, {rest}, {in_rest})"
    )]
    StepCallLane {
        kind: Int,
        handle: Int,
        in_handle: Int,
        next_kinds: Int,
        rest: List<Int>,
        in_rest: List<Int>,
    },
    #[k::syntax(
        "#schedulerResolveCallSlot({kind}, {target}, {in_handle}, {next_kinds}, {rest}, {in_rest})"
    )]
    ResolveCallSlot {
        kind: Int,
        target: Int,
        in_handle: Int,
        next_kinds: Int,
        rest: List<Int>,
        in_rest: List<Int>,
    },
    #[k::syntax("#schedulerConstructor({mint}, {index})")]
    Constructor { mint: Bool, index: Int },
    #[k::syntax("#schedulerAllocate({mint}, {index})")]
    Allocate { mint: Bool, index: Int },
    #[k::syntax("#schedulerAllocatedResource({mint})")]
    AllocatedResource { mint: Bool },
    #[k::syntax("#schedulerRouteResource({event}, {target})")]
    RouteResource {
        event: CoordinatorEvent,
        target: Int,
    },
    #[k::syntax("#schedulerAttachDestination({token}, {destination})")]
    AttachDestination { token: Int, destination: Int },
    #[k::syntax("#schedulerAttachTo({token}, {destination_process}, {slot})")]
    AttachTo {
        token: Int,
        destination_process: Int,
        slot: Int,
    },
    #[k::syntax("#schedulerCallResource({target})")]
    CallResource { target: Int },
    #[k::syntax("#schedulerFinishInputs({execution_size})")]
    FinishInputs { execution_size: Int },
    #[k::syntax("#schedulerFinalizeUtxos({slot}, {execution_size})")]
    FinalizeUtxos { slot: Int, execution_size: Int },
    #[k::syntax(
        "#schedulerUtxoTail({slot}, {process}, {cursor}, {remaining}, {methods}, {execution_size})"
    )]
    UtxoTail {
        slot: Int,
        process: Int,
        cursor: Int,
        remaining: List<CoordinatorEvent>,
        methods: List<List<Int>>,
        execution_size: Int,
    },
    #[k::syntax("#schedulerEmitAbi({methods}, {slot}, {execution_size})")]
    EmitAbi {
        methods: List<List<Int>>,
        slot: Int,
        execution_size: Int,
    },
    #[k::syntax("#schedulerFinalizeTokens({slot}, {execution_size})")]
    FinalizeTokens { slot: Int, execution_size: Int },
    #[k::syntax("#schedulerTokenInput({slot}, {process}, {owner}, {execution_size})")]
    TokenInput {
        slot: Int,
        process: Int,
        owner: Int,
        execution_size: Int,
    },
    #[k::syntax("#schedulerTokenSetter({event}, {slot}, {process}, {owner}, {execution_size})")]
    TokenSetter {
        event: CoordinatorEvent,
        slot: Int,
        process: Int,
        owner: Int,
        execution_size: Int,
    },
    #[k::syntax("#schedulerReadTokenTail({slot}, {process}, {initial_owner}, {execution_size})")]
    ReadTokenTail {
        slot: Int,
        process: Int,
        initial_owner: Int,
        execution_size: Int,
    },
    #[k::syntax("#schedulerTokenTail({slot}, {process}, {remaining}, {owner}, {execution_size})")]
    TokenTail {
        slot: Int,
        process: Int,
        remaining: List<CoordinatorEvent>,
        owner: Int,
        execution_size: Int,
    },
    #[k::syntax("#schedulerPendingConstructor({target})")]
    PendingConstructor { target: Int },
    #[k::syntax("#schedulerReceiveConstructor({handle}, {pending})")]
    ReceiveConstructor {
        handle: Int,
        pending: CoordinatorCallers,
    },
    #[k::syntax("#schedulerReadUtxoTail({slot}, {process}, {execution_size})")]
    ReadUtxoTail {
        slot: Int,
        process: Int,
        execution_size: Int,
    },
    #[k::syntax("#schedulerFinalizeToken({slot}, {process}, {execution_size})")]
    FinalizeToken {
        slot: Int,
        process: Int,
        execution_size: Int,
    },
}

#[k::constructors(sort = CoordinatorSchedulerError, result = k::KResult, internal)]
pub enum Failure {
    #[k::syntax("#schedulerMissingEntrypoint")]
    MissingEntrypoint(),
    #[k::syntax("#schedulerMissingEntry")]
    MissingEntry(),
    #[k::syntax("#schedulerUnexpectedEndOfTrace({process})")]
    UnexpectedEndOfTrace { process: Int },
    #[k::syntax("#schedulerMissingCoordinatorTrace({caller}, {step_index})")]
    MissingCoordinatorTrace { caller: Int, step_index: Int },
    #[k::syntax("#schedulerReturnWithoutCaller({process})")]
    ReturnWithoutCaller { process: Int },
    #[k::syntax("#schedulerUnassignedProcessTrace({process})")]
    UnassignedProcessTrace { process: Int },
    #[k::syntax("#schedulerUnconsumedSteps({process}, {next_step_index}, {remaining})")]
    UnconsumedSteps {
        process: Int,
        next_step_index: Int,
        remaining: Int,
    },
    #[k::syntax("#schedulerInvalidEffectDispatch")]
    InvalidEffectDispatch(),
    #[k::syntax("#schedulerUnhandledEffect({effect})")]
    UnhandledEffect { effect: String },
    #[k::syntax("#schedulerUnexpectedTransactionStep({process}, {step_index})")]
    UnexpectedTransactionStep { process: Int, step_index: Int },
    #[k::syntax("#schedulerMissingStorageLoad({process})")]
    MissingStorageLoad { process: Int },
    #[k::syntax("#schedulerMissingConstructorTrace({caller}, {step_index})")]
    MissingConstructorTrace { caller: Int, step_index: Int },
    #[k::syntax("#schedulerConstructorAlreadyPending({caller}, {target})")]
    ConstructorAlreadyPending { caller: Int, target: Int },
    #[k::syntax("#schedulerConstructorResumeWithoutPendingCall({process})")]
    ConstructorResumeWithoutPendingCall { process: Int },
    #[k::syntax("#schedulerDuplicateResource({holder}, {resource})")]
    DuplicateResource { holder: Int, resource: Int },
    #[k::syntax("#schedulerUnknownResource({holder}, {resource})")]
    UnknownResource { holder: Int, resource: Int },
    #[k::syntax("#schedulerTokenMethodTarget({holder}, {resource})")]
    TokenMethodTarget { holder: Int, resource: Int },
    #[k::syntax("#schedulerInvalidAttachment")]
    InvalidAttachment(),
    #[k::syntax("#schedulerInputTokenOwners")]
    InputTokenOwners(),
    #[k::syntax("#schedulerDetachedOutputToken")]
    DetachedOutputToken(),
    #[k::syntax("#schedulerMissingStorageRead({process}, {remaining})")]
    MissingStorageRead { process: Int, remaining: Int },
    #[k::syntax("#schedulerTooManyUtxos")]
    TooManyUtxos(),
    #[k::syntax("#schedulerTooManyTokens")]
    TooManyTokens(),
    #[k::syntax("#schedulerMalformedResourceArguments")]
    MalformedResourceArguments(),
    #[k::syntax("#schedulerInvalidCallResources")]
    InvalidCallResources(),
}

#[k::constructors(sort = CoordinatorSchedulerResult, result = k::KResult, internal)]
pub enum Outcome {
    #[k::syntax("#schedulerPending")]
    Waiting(),
    #[k::syntax(
        "#schedulerTransactionAccepted({events}, {execution_size}, {coordinators}, {utxos}, {tokens}, {statement})"
    )]
    TransactionAccepted {
        events: List<CoordinatorEvent>,
        execution_size: Int,
        coordinators: List<Int>,
        utxos: List<Int>,
        tokens: List<Int>,
        statement: SchedulerStatement,
    },
    #[k::syntax("#schedulerExecutionAccepted({events})")]
    ExecutionAccepted { events: List<CoordinatorEvent> },
    #[k::syntax("#schedulerRejected({error})")]
    Rejected { error: CoordinatorSchedulerError },
}

#[k::configuration]
pub struct CoordinatorScheduler {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: CoordinatorSchedulerResult,
    #[k::cell]
    pub processes: List<CoordinatorProcess>,
    #[k::cell]
    pub cursors: Map<Int, Int>,
    #[k::cell]
    pub current: Int,
    #[k::cell(name = "nextProcess")]
    pub next_process: Int,
    #[k::cell]
    pub calls: CoordinatorCallers,
    #[k::cell]
    pub scopes: List<CoordinatorEffectScope>,
    #[k::cell]
    pub head: Int,
    #[k::cell]
    pub pending: CoordinatorPendingEffect,
    #[k::cell]
    pub merged: List<CoordinatorEvent>,
    #[k::cell]
    pub coordinators: List<Int>,
    #[k::cell(name = "executionOnly")]
    pub execution_only: Bool,
    #[k::cell(name = "inputOwners")]
    pub input_owners: List<Int>,
    #[k::cell(name = "tokenInputsCount")]
    pub token_inputs_count: Int,
    #[k::cell]
    pub utxos: List<Int>,
    #[k::cell]
    pub tokens: List<Int>,
    #[k::cell(name = "utxoSlots")]
    pub utxo_slots: Map<Int, Int>,
    #[k::cell(name = "tokenSlots")]
    pub token_slots: Map<Int, Int>,
    #[k::cell]
    pub bindings: Map<SchedulerHandle, Int>,
    #[k::cell(name = "inputHandles")]
    pub input_handles: Map<SchedulerHandle, Int>,
    #[k::cell]
    pub constructors: Map<Int, CoordinatorCallers>,
    #[k::cell]
    pub attachments: Map<Int, Int>,
    #[k::cell]
    pub destinations: Map<Int, Int>,
    #[k::cell]
    pub registrations: Map<Int, List<List<Int>>>,
    #[k::cell]
    pub entry: SchedulerEntry,
    #[k::cell]
    pub inputs: List<SchedulerInputUtxo>,
    #[k::cell]
    pub outputs: List<SchedulerOutputUtxo>,
    #[k::cell(name = "inputTokens")]
    pub input_tokens: List<SchedulerInputToken>,
    #[k::cell(name = "outputTokens")]
    pub output_tokens: List<SchedulerOutputToken>,
    #[k::cell]
    pub signers: List<Int>,
}

impl CoordinatorScheduler {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] task: CoordinatorSchedulerInput) -> Self {
        Self {
            k: k::k![task],
            result: Outcome::Waiting(),
            processes: list::empty(),
            cursors: map::empty(),
            current: 0,
            next_process: 1,
            calls: Callers::Empty(),
            scopes: list::empty(),
            // Scope indexes are nonnegative. -1 denotes the end of the visible chain.
            head: -1,
            pending: Pending::Empty(),
            merged: list::empty(),
            coordinators: [0],
            execution_only: false,
            input_owners: [],
            token_inputs_count: 0,
            utxos: [],
            tokens: [],
            utxo_slots: map::empty(),
            token_slots: map::empty(),
            bindings: map::empty(),
            input_handles: map::empty(),
            constructors: map::empty(),
            attachments: map::empty(),
            destinations: map::empty(),
            registrations: map::empty(),
            entry: Entry::Entry([0, 0, 0, 0], [], []),
            inputs: [],
            outputs: [],
            input_tokens: [],
            output_tokens: [],
            signers: [],
        }
    }
}

// Validate the native u8 + [u32; 4] layout even in histories scheduling never reaches.
// Kind 3 is representable and remains a scheduling error at its original cursor.
#[k::function(total)]
fn WireHistories(processes: k::Term<List<CoordinatorProcess>>) -> k::Term<Bool>;

k::equations! {
    for WireHistories;
    histories_empty: ([]) => true;
    histories_next: ([Process::History(events), rest @ ..]) => WireEvents(events) && WireHistories(rest);
}

#[k::function(total)]
fn WireEvents(events: k::Term<List<CoordinatorEvent>>) -> k::Term<Bool>;

k::equations! {
    for WireEvents;
    events_empty: ([]) => true;
    events_next: ([event, rest @ ..]) => WireEvent(event) && WireEvents(rest);
}

#[k::function(total)]
fn WireEvent(event: k::Term<CoordinatorEvent>) -> k::Term<Bool>;

k::equations! {
    for WireEvent;
    wire_enter: (Event::EnterCall(resources, _, _)) => WireArguments(resources);
    wire_call: (Event::CallCoordinator(resources, _, _)) => WireArguments(resources);
    #[k::equation(owise)]
    wire_other: (_) => true;
}

#[k::function(total)]
fn WireArguments(resources: k::Term<SchedulerResources>) -> k::Term<Bool>;

k::equations! {
    for WireArguments;
    wire_arguments: (Resources::Args(kinds, handles)) =>
        kinds >= 0 && kinds <= 255 && list::size(handles) == 4 && WireHandles(handles);
}

#[k::function(total)]
fn WireHandles(handles: k::Term<List<Int>>) -> k::Term<Bool>;

k::equations! {
    for WireHandles;
    handles_empty: ([]) => true;
    handles_next: ([handle, rest @ ..]) => handle >= 0 && handle <= 4294967295 && WireHandles(rest);
}

#[k::function(total)]
fn RootEntry(process: k::Term<CoordinatorProcess>) -> k::Term<CoordinatorSchedulerTask>;

#[k::function(partial)]
fn Fetch(
    process: k::Term<CoordinatorProcess>,
    index: k::Term<Int>,
) -> k::Term<CoordinatorSchedulerTask>;

#[k::function(total)]
fn CheckTail(
    trace: k::Term<CoordinatorProcess>,
    process: k::Term<Int>,
    execution_size: k::Term<Int>,
) -> k::Term<CoordinatorSchedulerTask>;

#[k::function(total)]
fn AcceptEntry(event: k::Term<CoordinatorEvent>) -> k::Term<CoordinatorSchedulerTask>;

#[k::function(total)]
fn CalleeEntry(
    trace: k::Term<CoordinatorProcess>,
    resources: k::Term<SchedulerResources>,
) -> k::Term<CoordinatorSchedulerTask>;

#[k::function(total)]
fn DispatchLocal(
    event: k::Term<CoordinatorEvent>,
    index: k::Term<Int>,
) -> k::Term<CoordinatorSchedulerTask>;

#[k::function(total)]
fn LeadingUtxo(
    trace: k::Term<CoordinatorProcess>,
    methods: k::Term<List<List<Int>>>,
    rest: k::Term<List<SchedulerInputMethods>>,
) -> k::Term<CoordinatorSchedulerTask>;

#[k::function(total)]
fn LeadingToken(trace: k::Term<CoordinatorProcess>) -> k::Term<CoordinatorSchedulerTask>;

// A cursor advances only after Fetch succeeds or a leading storage load is consumed.
#[k::function(partial)]
fn Remaining(
    trace: k::Term<CoordinatorProcess>,
    cursor: k::Term<Int>,
) -> k::Term<List<CoordinatorEvent>>;

#[k::function(total)]
fn InsertSigner(key: k::Term<Int>, signers: k::Term<List<Int>>) -> k::Term<List<Int>>;

k::equations! {
    for LeadingUtxo;
    leading_utxo: (Process::History([load @ Event::SetStorage(StorageKind::Utxo(), _, _), ..]), methods, rest) =>
        Task::RequireUtxo(load, methods, rest);
    #[k::equation(owise)]
    wrong_utxo_entry: (_, _, _) => Task::MissingLoad();
}

k::equations! {
    for LeadingToken;
    leading_token: (Process::History([load @ Event::SetStorage(StorageKind::Token(_), _, _), ..])) =>
        Task::InspectToken(load);
    #[k::equation(owise)]
    no_token_entry: (_) => Task::InputsDone();
}

k::equations! {
    for Remaining;
    remaining: (Process::History(events), cursor) => list::range(events, cursor, 0);
}

k::equations! {
    for InsertSigner;
    signer_empty: (key, []) => [key];
    signer_insert: (key, [first, rest @ ..]) => InsertSignerAt(key, first, rest);
}

#[k::function(total)]
fn InsertSignerAt(
    key: k::Term<Int>,
    first: k::Term<Int>,
    rest: k::Term<List<Int>>,
) -> k::Term<List<Int>> {
    if key == first {
        list::concat(list::item(first), rest)
    } else if key < first {
        list::concat(list::item(key), list::concat(list::item(first), rest))
    } else {
        list::concat(list::item(first), InsertSigner(key, rest))
    }
}

#[k::function(total)]
fn GateConstructor(
    mint: k::Term<Bool>,
    index: k::Term<Int>,
    constructors: k::Term<CoordinatorCallers>,
    pending: k::Term<CoordinatorPendingEffect>,
) -> k::Term<CoordinatorSchedulerTask>;

k::equations! {
    for GateConstructor;
    constructor_already_pending: (_, _, Callers::Calling(target, _), Pending::Empty()) => Task::PendingConstructor(target);
    #[k::equation(owise)]
    constructor_ready: (mint, index, _, _) => Task::Allocate(mint, index);
}

#[k::function(
    total,
    underspecified = "only called on token input processes validated by LeadingToken"
)]
fn TokenSetter(
    trace: k::Term<CoordinatorProcess>,
    slot: k::Term<Int>,
    process: k::Term<Int>,
    owner: k::Term<Int>,
    execution_size: k::Term<Int>,
) -> k::Term<CoordinatorSchedulerTask>;

k::equations! {
    for TokenSetter;
    token_setter: (Process::History([setter @ Event::SetStorage(StorageKind::Token(_), _, _), ..]), slot, process, owner, size)
        => Task::TokenSetter(setter, slot, process, owner, size);
}

#[k::function(total)]
fn TailCount(
    all_processes: k::Term<Bool>,
    process_count: k::Term<Int>,
    coordinators: k::Term<List<Int>>,
) -> k::Term<Int> {
    if all_processes {
        process_count
    } else {
        list::size(coordinators)
    }
}

// CheckTails bounds the index against the selected count before calling this function.
#[k::function(partial)]
fn TailProcess(
    all_processes: k::Term<Bool>,
    index: k::Term<Int>,
    coordinators: k::Term<List<Int>>,
) -> k::Term<Int> {
    if all_processes {
        index
    } else {
        list::get(coordinators, index)
    }
}

k::equations! {
    for RootEntry;
    read_root_entry: (Process::History([first, ..])) => AcceptEntry(first);
    root_has_no_entry: (Process::History([])) => Task::InvalidEntry();
}

k::equations! {
    for Fetch;
    #[k::requires(index >= 0 && index < list::size(events))]
    at_cursor: (Process::History(events), index) => Task::Fetched(list::get(events, index), index);
    #[k::equation(owise)]
    past_cursor: (_, _) => Task::LocalEnd();
}

k::equations! {
    for CheckTail;
    at_finalization: (Process::History(events), process, execution_size) =>
        Task::CheckTail(process, list::size(events), execution_size);
}

k::equations! {
    for DispatchLocal;
    with_head_add: (event @ Event::AddEffectHandler(_), _) => Task::WithHead(event);
    with_head_pop: (event @ Event::PopEffectHandlerFrame(), _) => Task::WithHead(event);
    with_head_enter: (event @ Event::EnterEffectHandler(_, _, _), _) => Task::WithHead(event);
    reject_begin: (Event::BeginExecution(_, _, _), index) => Task::RejectFlat(index);
    reject_skip: (Event::SkipEffectHandler(), index) => Task::RejectFlat(index);
    reject_finalize: (Event::FinalizeCoordinator(), index) => Task::RejectFlat(index);
    reject_finish: (Event::FinishTransaction(), index) => Task::RejectFlat(index);
    reject_set_storage: (Event::SetStorage(_, _, _), index) => Task::RejectFlat(index);
    reject_preload: (Event::PreloadMethod(_), index) => Task::RejectFlat(index);
    reject_get_storage: (Event::GetStorage(_), index) => Task::RejectFlat(index);
    reject_get_token_storage: (Event::GetTokenStorage(_, _), index) => Task::RejectFlat(index);
    reject_read_abi: (Event::ReadAbi(_), index) => Task::RejectFlat(index);
    reject_skip_consumed: (Event::SkipConsumed(), index) => Task::RejectFlat(index);
    #[k::equation(owise)]
    local_event: (event, index) => Task::Dispatch(event, index);
}

k::equations! {
    for AcceptEntry;
    is_enter_call: (event @ Event::EnterCall(_, _, _)) => Task::Entry(event);
    #[k::equation(owise)]
    is_not_enter_call: (_) => Task::InvalidEntry();
}

k::equations! {
    for CalleeEntry;
    callee_enter: (Process::History([Event::EnterCall(incoming, _, _), ..]), resources) =>
        Task::CheckCallResources(resources, incoming);
    #[k::equation(owise)]
    callee_missing_entry: (_, _) => Task::InvalidEntry();
}

k::rules! {
    for CoordinatorScheduler;

    #[k::requires(list::size(processes) == 0)]
    transaction_no_entrypoint: { result: Outcome::Waiting(), k: [Request::ScheduleTransaction(processes, _, _)] }
        => { k: [], result: Outcome::Rejected(Failure::MissingEntrypoint()) };

    #[k::requires(list::size(processes) > 0 && !WireHistories(processes))]
    transaction_malformed_resources: { result: Outcome::Waiting(), k: [Request::ScheduleTransaction(processes, _, _)] }
        => { k: [], result: Outcome::Rejected(Failure::MalformedResourceArguments()) };

    #[k::requires(list::size(processes) > 0 && WireHistories(processes))]
    transaction_load: { result: Outcome::Waiting(), k: [Request::ScheduleTransaction(processes, methods, owners)] }
        => { k: [Task::LoadInputs(methods)], processes: processes, input_owners: owners };

    loaded_utxos: { result: Outcome::Waiting(), k: [Task::LoadInputs([])] }
        => { k: [Task::LoadTokens()] };

    #[k::requires(process >= list::size(processes))]
    missing_input_process: { result: Outcome::Waiting(), k: [Task::LoadInputs([_, ..])],
        next_process: process, processes: processes }
        => { k: [], result: Outcome::Rejected(Failure::MissingStorageLoad(process)) };

    #[k::requires(process < list::size(processes))]
    inspect_input_utxo: { result: Outcome::Waiting(), k: [Task::LoadInputs([InputMethods::Methods(methods), rest @ ..])],
        next_process: process, processes: processes }
        => { k: [LeadingUtxo(list::get(processes, process), methods, rest)] };

    invalid_input_load: { result: Outcome::Waiting(), k: [Task::MissingLoad()], next_process: process }
        => { k: [], result: Outcome::Rejected(Failure::MissingStorageLoad(process)) };

    load_input_utxo: { result: Outcome::Waiting(),
        k: [Task::RequireUtxo(load @ Event::SetStorage(StorageKind::Utxo(), storage, handle), methods, rest)],
        next_process: process, inputs: inputs, merged: merged, registrations: registrations,
        cursors: cursors, utxos: utxos, utxo_slots: slots }
        => { k: [Task::BindInputHandle(0, handle, process, Task::EmitPreloads(methods, rest))],
            next_process: process + 1, cursors: map::update(cursors, process, 1),
            inputs: list::concat(inputs, list::item(InputUtxo::InputUtxo(storage, methods))),
            merged: list::concat(merged, list::item(load)),
            registrations: map::update(registrations, process, methods),
            utxo_slots: map::update(slots, process, list::size(utxos)),
            utxos: list::concat(utxos, list::item(process)) };

    emit_preload: { result: Outcome::Waiting(), k: [Task::EmitPreloads([method, methods @ ..], rest)], merged: merged }
        => { k: [Task::EmitPreloads(methods, rest)], merged: list::concat(merged, list::item(Event::PreloadMethod(method))) };

    preloads_done: { result: Outcome::Waiting(), k: [Task::EmitPreloads([], rest)] }
        => { k: [Task::LoadInputs(rest)] };

    #[k::requires(process < list::size(processes))]
    inspect_token_input: { result: Outcome::Waiting(), k: [Task::LoadTokens()],
        next_process: process, processes: processes }
        => { k: [LeadingToken(list::get(processes, process))] };

    #[k::requires(process >= list::size(processes))]
    no_more_processes: { result: Outcome::Waiting(), k: [Task::LoadTokens()], next_process: process, processes: processes }
        => { k: [Task::InputsDone()] };

    load_input_token: { result: Outcome::Waiting(), k: [Task::InspectToken(load @ Event::SetStorage(StorageKind::Token(_), _, handle))],
        next_process: process, tokens: tokens, token_slots: slots, token_inputs_count: count,
        cursors: cursors, merged: merged }
        => { k: [Task::BindInputHandle(0, handle, process, Task::LoadTokens())],
            next_process: process + 1, cursors: map::update(cursors, process, 1), token_inputs_count: count + 1,
            token_slots: map::update(slots, process, list::size(tokens)),
            tokens: list::concat(tokens, list::item(process)), merged: list::concat(merged, list::item(load)) };

    load_root_after_inputs: { result: Outcome::Waiting(), k: [Task::InputsDone()], processes: processes }
        => { k: [RootEntry(list::get(processes, 0))] };

    #[k::requires(map::in_keys(Handle::Key(holder, handle), input_handles))]
    duplicate_input_handle: { result: Outcome::Waiting(), k: [Task::BindInputHandle(holder, handle, _, _)], input_handles: input_handles }
        => { k: [], result: Outcome::Rejected(Failure::DuplicateResource(holder, handle)) };

    #[k::requires(!map::in_keys(Handle::Key(holder, handle), input_handles))]
    bind_input_handle: { result: Outcome::Waiting(), k: [Task::BindInputHandle(holder, handle, target, next)], input_handles: input_handles }
        => { k: [next], input_handles: map::update(input_handles, Handle::Key(holder, handle), target) };

    #[k::requires(map::in_keys(Handle::Key(holder, handle), bindings))]
    duplicate_binding: { result: Outcome::Waiting(), k: [Task::BindResource(holder, handle, _, _)], bindings: bindings }
        => { k: [], result: Outcome::Rejected(Failure::DuplicateResource(holder, handle)) };

    #[k::requires(!map::in_keys(Handle::Key(holder, handle), bindings))]
    bind_resource: { result: Outcome::Waiting(), k: [Task::BindResource(holder, handle, target, next)], bindings: bindings }
        => { k: [next], bindings: map::update(bindings, Handle::Key(holder, handle), target) };

    #[k::requires(list::size(processes) == 0)]
    execution_no_entrypoint: { result: Outcome::Waiting(), k: [Request::ScheduleExecution(processes)] }
        => { k: [], result: Outcome::Rejected(Failure::MissingEntrypoint()) };

    #[k::requires(list::size(processes) > 0 && !WireHistories(processes))]
    execution_malformed_resources: { result: Outcome::Waiting(), k: [Request::ScheduleExecution(processes)] }
        => { k: [], result: Outcome::Rejected(Failure::MalformedResourceArguments()) };

    #[k::requires(list::size(processes) > 0 && WireHistories(processes))]
    execution_load: { result: Outcome::Waiting(), k: [Request::ScheduleExecution(processes)] }
        => { k: [Task::LoadInputs([])], processes: processes, execution_only: true };

    root_enter: { result: Outcome::Waiting(), k: [Task::Entry(Event::EnterCall(Resources::Args(kinds, handles), method, arguments))] }
        => { k: [Task::BindEntryLanes(kinds, handles, [], method, arguments)] };

    entry_lanes_done: { result: Outcome::Waiting(), k: [Task::BindEntryLanes(_, [], ids, method, arguments)], merged: merged }
        => { k: [Task::Read()], entry: Entry::Entry(ids, method, arguments),
            merged: list::concat(merged, list::item(Event::BeginExecution(ids, method, arguments))) };

    entry_lane_next: { result: Outcome::Waiting(), k: [Task::BindEntryLanes(kinds, [handle, rest @ ..], ids, method, arguments)] }
        => { k: [Task::StepEntryLane(kinds % 4, handle, kinds / 4, rest, ids, method, arguments)] };

    entry_lane_empty: { result: Outcome::Waiting(), k: [Task::StepEntryLane(0, _, next_kinds, rest, ids, method, arguments)] }
        => { k: [Task::BindEntryLanes(next_kinds, rest, list::concat(ids, [0]), method, arguments)] };

    entry_lane_invalid_kind: { result: Outcome::Waiting(), k: [Task::StepEntryLane(3, _, _, _, _, _, _)] }
        => { k: [], result: Outcome::Rejected(Failure::InvalidCallResources()) };

    #[k::requires(kind != 0 && kind != 3 && !map::in_keys(Handle::Key(0, handle), input_handles))]
    entry_lane_unknown_input: { result: Outcome::Waiting(), k: [Task::StepEntryLane(kind, handle, _, _, _, _, _)], input_handles: input_handles }
        => { k: [], result: Outcome::Rejected(Failure::UnknownResource(0, handle)) };

    #[k::requires(kind != 0 && kind != 3 && map::in_keys(Handle::Key(0, handle), input_handles))]
    entry_lane_resolve: { result: Outcome::Waiting(), k: [Task::StepEntryLane(kind, handle, next_kinds, rest, ids, method, arguments)], input_handles: input_handles }
        => { k: [Task::ResolveEntrySlot(kind, handle, map::get_or_default(input_handles, Handle::Key(0, handle), -1), next_kinds, rest, ids, method, arguments)] };

    #[k::requires(map::in_keys(target, utxo_slots))]
    entry_slot_utxo: { result: Outcome::Waiting(),
        k: [Task::ResolveEntrySlot(1, handle, target, next_kinds, rest, ids, method, arguments)], utxo_slots: utxo_slots }
        => { k: [Task::BindResource(0, handle, target, Task::BindEntryLanes(next_kinds, rest,
            list::concat(ids, [map::get_or_default(utxo_slots, target, 0) * 4 + 1]), method, arguments))] };

    #[k::requires(map::in_keys(target, token_slots))]
    entry_slot_token: { result: Outcome::Waiting(),
        k: [Task::ResolveEntrySlot(2, handle, target, next_kinds, rest, ids, method, arguments)], token_slots: token_slots }
        => { k: [Task::BindResource(0, handle, target, Task::BindEntryLanes(next_kinds, rest,
            list::concat(ids, [map::get_or_default(token_slots, target, 0) * 4 + 2]), method, arguments))] };

    #[k::rule(owise)]
    entry_slot_wrong_kind: { result: Outcome::Waiting(), k: [Task::ResolveEntrySlot(_, _, _, _, _, _, _, _)] }
        => { k: [], result: Outcome::Rejected(Failure::InvalidCallResources()) };

    missing_entry: { result: Outcome::Waiting(), k: [Task::InvalidEntry()] }
        => { k: [], result: Outcome::Rejected(Failure::MissingEntry()) };

    read_local: { result: Outcome::Waiting(), k: [Task::Read()], processes: processes, current: current, cursors: cursors }
        => { k: [Fetch(list::get(processes, current), map::get_or_default(cursors, current, 0))] };

    unexpected_end: { result: Outcome::Waiting(), k: [Task::LocalEnd()], current: current }
        => { k: [], result: Outcome::Rejected(Failure::UnexpectedEndOfTrace(current)) };

    consume_local: { result: Outcome::Waiting(), k: [Task::Fetched(event, index)], current: current, cursors: cursors, merged: merged }
        => { k: [DispatchLocal(event, index)], cursors: map::update(cursors, current, index + 1),
            merged: list::concat(merged, list::item(event)) };

    #[k::requires(next_process >= list::size(processes))]
    missing_callee: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::CallCoordinator(_, _, _), index)],
        current: current, next_process: next_process, processes: processes }
        => { k: [], result: Outcome::Rejected(Failure::MissingCoordinatorTrace(current, index)) };

    #[k::requires(next_process < list::size(processes))]
    call: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::CallCoordinator(resources, _, _), _)],
        next_process: next_process, processes: processes }
        => { k: [CalleeEntry(list::get(processes, next_process), resources)] };

    #[k::requires(kinds != in_kinds)]
    call_resources_kinds_mismatch: { result: Outcome::Waiting(),
        k: [Task::CheckCallResources(Resources::Args(kinds, _), Resources::Args(in_kinds, _))] }
        => { k: [], result: Outcome::Rejected(Failure::InvalidCallResources()) };

    #[k::requires(kinds == in_kinds)]
    call_resources_kinds_match: { result: Outcome::Waiting(),
        k: [Task::CheckCallResources(Resources::Args(kinds, handles), Resources::Args(in_kinds, in_handles))] }
        => { k: [Task::BindCallLanes(kinds, handles, in_handles)] };

    call_lanes_done: { result: Outcome::Waiting(), k: [Task::BindCallLanes(_, [], [])],
        current: current, next_process: target, calls: calls, coordinators: coordinators }
        => { k: [Task::Read()], current: target, next_process: target + 1,
            calls: Callers::Calling(current, calls),
            coordinators: list::concat(coordinators, list::item(target)) };

    call_lane_next: { result: Outcome::Waiting(), k: [Task::BindCallLanes(kinds, [handle, rest @ ..], [in_handle, in_rest @ ..])] }
        => { k: [Task::StepCallLane(kinds % 4, handle, in_handle, kinds / 4, rest, in_rest)] };

    call_lane_empty: { result: Outcome::Waiting(), k: [Task::StepCallLane(0, _, _, next_kinds, rest, in_rest)] }
        => { k: [Task::BindCallLanes(next_kinds, rest, in_rest)] };

    #[k::requires(kind != 0 && !map::in_keys(Handle::Key(current, handle), bindings))]
    call_lane_unknown: { result: Outcome::Waiting(), k: [Task::StepCallLane(kind, handle, _, _, _, _)],
        current: current, bindings: bindings }
        => { k: [], result: Outcome::Rejected(Failure::UnknownResource(current, handle)) };

    #[k::requires(kind != 0 && map::in_keys(Handle::Key(current, handle), bindings))]
    call_lane_resolve: { result: Outcome::Waiting(), k: [Task::StepCallLane(kind, handle, in_handle, next_kinds, rest, in_rest)],
        current: current, bindings: bindings }
        => { k: [Task::ResolveCallSlot(kind, map::get_or_default(bindings, Handle::Key(current, handle), -1),
            in_handle, next_kinds, rest, in_rest)] };

    #[k::requires(map::in_keys(target, utxo_slots))]
    call_slot_utxo: { result: Outcome::Waiting(),
        k: [Task::ResolveCallSlot(1, target, in_handle, next_kinds, rest, in_rest)],
        next_process: callee, utxo_slots: utxo_slots }
        => { k: [Task::BindResource(callee, in_handle, target, Task::BindCallLanes(next_kinds, rest, in_rest))] };

    #[k::requires(map::in_keys(target, token_slots))]
    call_slot_token: { result: Outcome::Waiting(),
        k: [Task::ResolveCallSlot(2, target, in_handle, next_kinds, rest, in_rest)],
        next_process: callee, token_slots: token_slots }
        => { k: [Task::BindResource(callee, in_handle, target, Task::BindCallLanes(next_kinds, rest, in_rest))] };

    #[k::rule(owise)]
    call_slot_wrong_kind: { result: Outcome::Waiting(), k: [Task::ResolveCallSlot(_, _, _, _, _, _)] }
        => { k: [], result: Outcome::Rejected(Failure::InvalidCallResources()) };

    return_to_caller: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::Return(_), _)],
        calls: Callers::Calling(caller, rest), current: _ }
        => { k: [Task::Read()], current: caller, calls: rest };

    #[k::requires(current != 0)]
    return_without_caller: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::Return(_), _)],
        calls: Callers::Empty(), current: current }
        => { k: [], result: Outcome::Rejected(Failure::ReturnWithoutCaller(current)) };

    root_return: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::Return(_), _)],
        current: 0, calls: Callers::Empty() }
        => { k: [Task::Finish()] };

    local_enter: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::EnterCall(_, _, _), _)] } => { k: [Task::Read()] };
    local_receive: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::ReceiveCallResult(_), _)] } => { k: [Task::Read()] };
    local_has_method: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::HasMethod(_, _, _), _)] } => { k: [Task::Read()] };
    local_signer: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::AssertSignedBy(key), _)], signers: signers }
        => { k: [Task::Read()], signers: InsertSigner(key, signers) };

    local_enter_constructor: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::EnterConstructor(_, _), _)] }
        => { k: [Task::Read()] };

    local_enter_mint: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::EnterMint(_, _, _), _)] }
        => { k: [Task::Read()] };

    start_utxo: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::NewUtxo(_, _), index)] }
        => { k: [Task::Constructor(false, index)] };

    start_token: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::Mint(_, _), index)] }
        => { k: [Task::Constructor(true, index)] };

    check_constructor_pending: { result: Outcome::Waiting(), k: [Task::Constructor(mint, index)],
        constructors: constructors, current: current, pending: pending }
        => { k: [GateConstructor(mint, index, map::get_or_default(constructors, current, Callers::Empty()), pending)] };

    constructor_has_pending: { result: Outcome::Waiting(), k: [Task::PendingConstructor(target)], current: current }
        => { k: [], result: Outcome::Rejected(Failure::ConstructorAlreadyPending(current, target)) };

    #[k::requires(target >= list::size(processes))]
    no_constructor_trace: { result: Outcome::Waiting(), k: [Task::Allocate(_, index)],
        next_process: target, processes: processes, current: current }
        => { k: [], result: Outcome::Rejected(Failure::MissingConstructorTrace(current, index)) };

    #[k::requires(target < list::size(processes))]
    assign_constructor_trace: { result: Outcome::Waiting(), k: [Task::Allocate(mint, _)],
        next_process: target, processes: processes, current: current, constructors: constructors }
        => { k: [Task::AllocatedResource(mint)], constructors: map::update(constructors, current,
            Callers::Calling(target, map::get_or_default(constructors, current, Callers::Empty()))) };

    allocate_utxo: { result: Outcome::Waiting(), k: [Task::AllocatedResource(false)],
        next_process: target, utxos: utxos, utxo_slots: slots }
        => { k: [Task::CallResource(target)], next_process: target + 1,
            utxo_slots: map::update(slots, target, list::size(utxos)),
            utxos: list::concat(utxos, list::item(target)) };

    allocate_token: { result: Outcome::Waiting(), k: [Task::AllocatedResource(true)],
        next_process: target, tokens: tokens, token_slots: slots }
        => { k: [Task::CallResource(target)], next_process: target + 1,
            token_slots: map::update(slots, target, list::size(tokens)),
            tokens: list::concat(tokens, list::item(target)) };

    call_resource: { result: Outcome::Waiting(), k: [Task::CallResource(target)], calls: calls, current: current }
        => { k: [Task::Read()], current: target, calls: Callers::Calling(current, calls) };

    read_pending_constructor: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::ReceiveNewResourceHandle(handle), _)],
        current: current, constructors: constructors }
        => { k: [Task::ReceiveConstructor(handle, map::get_or_default(constructors, current, Callers::Empty()))] };

    constructor_not_pending: { result: Outcome::Waiting(), k: [Task::ReceiveConstructor(_, Callers::Empty())],
        current: current }
        => { k: [], result: Outcome::Rejected(Failure::ConstructorResumeWithoutPendingCall(current)) };

    receive_constructor: { result: Outcome::Waiting(), k: [Task::ReceiveConstructor(handle, Callers::Calling(target, rest))],
        current: current, constructors: constructors }
        => { k: [Task::BindResource(current, handle, target, Task::Read())],
            constructors: map::update(constructors, current, rest) };

    dispatch_method: { result: Outcome::Waiting(), k: [Task::Dispatch(event @ Event::CallMethod(resource, _, _), _)],
        current: current, bindings: bindings }
        => { k: [Task::RouteResource(event, map::get_or_default(bindings, Handle::Key(current, resource), -1))] };

    dispatch_attach: { result: Outcome::Waiting(), k: [Task::Dispatch(event @ Event::Attach(token, _), _)],
        current: current, bindings: bindings }
        => { k: [Task::RouteResource(event, map::get_or_default(bindings, Handle::Key(current, token), -1))] };

    dispatch_upcast: { result: Outcome::Waiting(), k: [Task::Dispatch(event @ Event::Upcast(source, _), _)],
        current: current, bindings: bindings }
        => { k: [Task::RouteResource(event, map::get_or_default(bindings, Handle::Key(current, source), -1))] };

    unknown_method_resource: { result: Outcome::Waiting(), k: [Task::RouteResource(Event::CallMethod(resource, _, _), -1)],
        current: current }
        => { k: [], result: Outcome::Rejected(Failure::UnknownResource(current, resource)) };

    unknown_attach_resource: { result: Outcome::Waiting(), k: [Task::RouteResource(Event::Attach(token, _), -1)],
        current: current }
        => { k: [], result: Outcome::Rejected(Failure::UnknownResource(current, token)) };

    unknown_upcast_resource: { result: Outcome::Waiting(), k: [Task::RouteResource(Event::Upcast(source, _), -1)],
        current: current }
        => { k: [], result: Outcome::Rejected(Failure::UnknownResource(current, source)) };

    #[k::requires(target >= 0 && map::in_keys(target, tokens))]
    method_requires_utxo: { result: Outcome::Waiting(), k: [Task::RouteResource(Event::CallMethod(resource, _, _), target)],
        current: current, token_slots: tokens }
        => { k: [], result: Outcome::Rejected(Failure::TokenMethodTarget(current, resource)) };

    #[k::requires(target >= 0 && !map::in_keys(target, tokens))]
    method_target: { result: Outcome::Waiting(), k: [Task::RouteResource(Event::CallMethod(_, _, _), target)], token_slots: tokens }
        => { k: [Task::CallResource(target)] };

    #[k::requires(target >= 0)]
    upcast_target: { result: Outcome::Waiting(), k: [Task::RouteResource(Event::Upcast(_, handle), target)], current: current }
        => { k: [Task::BindResource(current, handle, target, Task::Read())] };

    #[k::requires(target >= 0 && !map::in_keys(target, tokens))]
    attach_requires_token: { result: Outcome::Waiting(), k: [Task::RouteResource(Event::Attach(_, _), target)], token_slots: tokens }
        => { k: [], result: Outcome::Rejected(Failure::InvalidAttachment()) };

    #[k::requires(target >= 0 && map::in_keys(target, tokens))]
    attach_token_target: { result: Outcome::Waiting(), k: [Task::RouteResource(Event::Attach(_, destination), target)], token_slots: tokens }
        => { k: [Task::AttachDestination(target, destination)] };

    #[k::requires(!map::in_keys(Handle::Key(current, destination), bindings))]
    unknown_attach_destination: { result: Outcome::Waiting(), k: [Task::AttachDestination(_, destination)],
        current: current, bindings: bindings }
        => { k: [], result: Outcome::Rejected(Failure::UnknownResource(current, destination)) };

    #[k::requires(map::in_keys(Handle::Key(current, destination), bindings))]
    find_attach_destination: { result: Outcome::Waiting(), k: [Task::AttachDestination(token, destination)],
        current: current, bindings: bindings, utxo_slots: slots }
        => { k: [Task::AttachTo(token, map::get_or_default(bindings, Handle::Key(current, destination), -1),
            map::get_or_default(slots, map::get_or_default(bindings, Handle::Key(current, destination), -1), -1))] };

    attach_requires_destination_utxo: { result: Outcome::Waiting(), k: [Task::AttachTo(_, _, -1)] }
        => { k: [], result: Outcome::Rejected(Failure::InvalidAttachment()) };

    #[k::requires(slot >= 0 && map::in_keys(token, attachments))]
    attach_already_pending: { result: Outcome::Waiting(), k: [Task::AttachTo(token, _, slot)], attachments: attachments }
        => { k: [], result: Outcome::Rejected(Failure::InvalidAttachment()) };

    #[k::requires(slot >= 0 && !map::in_keys(token, attachments))]
    attach_destination: { result: Outcome::Waiting(), k: [Task::AttachTo(token, destination, slot)],
        attachments: attachments, destinations: destinations }
        => { k: [Task::CallResource(token)], attachments: map::update(attachments, token, destination),
            destinations: map::update(destinations, token, slot) };

    #[k::requires(!map::in_keys(current, attachments))]
    attach_entry_not_pending: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::EnterAttach(_, _), _)],
        current: current, attachments: attachments }
        => { k: [], result: Outcome::Rejected(Failure::InvalidAttachment()) };

    #[k::requires(map::in_keys(current, attachments))]
    attach_entry: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::EnterAttach(_, handle), _)],
        current: current, attachments: attachments }
        => { k: [Task::BindResource(current, handle, map::get_or_default(attachments, current, -1), Task::Read())],
            attachments: map::remove(attachments, current) };

    reset_registrations_on_yield: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::YieldBegin(), _)],
        current: current, registrations: registrations }
        => { k: [Task::Read()], registrations: map::remove(registrations, current) };

    register_method: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::RegisterMethod(method), _)],
        current: current, registrations: registrations }
        => { k: [Task::Read()], registrations: map::update(registrations, current,
            list::concat(map::get_or_default(registrations, current, []), list::item(method))) };

    push_scope: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::PushEffectHandlerFrame(_), _)],
        current: current, scopes: scopes, head: head }
        => { k: [Task::Read()], scopes: list::concat(scopes, list::item(Scope::Frame(head, current, set::empty()))),
            head: list::size(scopes) };

    missing_scope: { result: Outcome::Waiting(), k: [Task::WithHead(_)], head: -1 }
        => { k: [], result: Outcome::Rejected(Failure::InvalidEffectDispatch()) };

    #[k::requires(head >= 0)]
    load_scope: { result: Outcome::Waiting(), k: [Task::WithHead(event)], head: head, scopes: scopes }
        => { k: [Task::UseScope(event, list::get(scopes, head))] };

    register_handler: { result: Outcome::Waiting(), k: [Task::UseScope(Event::AddEffectHandler(effect), Scope::Frame(parent, owner, effects))],
        head: head, scopes: scopes }
        => { k: [Task::Read()], scopes: list::update(scopes, head,
            Scope::Frame(parent, owner, set::union(effects, set::item(effect)))) };

    pop_scope: { result: Outcome::Waiting(), k: [Task::UseScope(Event::PopEffectHandlerFrame(), Scope::Frame(parent, _, _))], head: _ }
        => { k: [Task::Read()], head: parent };

    enter_handler: { result: Outcome::Waiting(), k: [Task::UseScope(Event::EnterEffectHandler(_, _, _), Scope::Frame(parent, _, _))], head: _ }
        => { k: [Task::Read()], head: parent };

    raise_effect: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::RaiseEffect(effect, _), _)],
        pending: rest, current: raiser, head: head }
        => { k: [Task::SearchEffect(effect)], pending: Pending::Raised(raiser, head, rest) };

    unhandled_effect: { result: Outcome::Waiting(), k: [Task::SearchEffect(effect)], head: -1 }
        => { k: [], result: Outcome::Rejected(Failure::UnhandledEffect(effect)) };

    #[k::requires(head >= 0)]
    search_scope: { result: Outcome::Waiting(), k: [Task::SearchEffect(effect)], head: head, scopes: scopes }
        => { k: [Task::SearchScope(effect, list::get(scopes, head))] };

    #[k::requires(set::contains(effect, effects))]
    select_handler: { result: Outcome::Waiting(), k: [Task::SearchScope(effect, Scope::Frame(_, owner, effects))], current: _ }
        => { k: [Task::Read()], current: owner };

    #[k::requires(!set::contains(effect, effects))]
    skip_scope: { result: Outcome::Waiting(), k: [Task::SearchScope(effect, Scope::Frame(parent, _, effects))], head: _, merged: merged }
        => { k: [Task::SearchEffect(effect)], head: parent,
            merged: list::concat(merged, list::item(Event::SkipEffectHandler())) };

    accept_handler: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::ExitEffectHandler(_), _)],
        pending: Pending::Raised(raiser, saved_head, _), current: _, head: _ }
        => { k: [Task::Read()], current: raiser, head: saved_head };

    exit_without_raise: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::ExitEffectHandler(_), _)], pending: Pending::Empty() }
        => { k: [], result: Outcome::Rejected(Failure::InvalidEffectDispatch()) };

    #[k::requires(current == raiser)]
    resume_raiser: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::ResumeEffect(_), _)],
        current: current, pending: Pending::Raised(raiser, _, rest) }
        => { k: [Task::Read()], pending: rest };

    #[k::rule(owise)]
    resume_wrong_raiser: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::ResumeEffect(_), _)],
        pending: Pending::Raised(_, _, _) }
        => { k: [], result: Outcome::Rejected(Failure::InvalidEffectDispatch()) };

    resume_without_raise: { result: Outcome::Waiting(), k: [Task::Dispatch(Event::ResumeEffect(_), _)], pending: Pending::Empty() }
        => { k: [], result: Outcome::Rejected(Failure::InvalidEffectDispatch()) };

    reject_flat_event: { result: Outcome::Waiting(), k: [Task::RejectFlat(index)], current: current }
        => { k: [], result: Outcome::Rejected(Failure::UnexpectedTransactionStep(current, index)) };

    #[k::requires(next_process < list::size(processes))]
    unassigned_process: { result: Outcome::Waiting(), k: [Task::Finish()], next_process: next_process, processes: processes }
        => { k: [], result: Outcome::Rejected(Failure::UnassignedProcessTrace(next_process)) };

    #[k::requires(next_process >= list::size(processes))]
    check_allocations: { result: Outcome::Waiting(), k: [Task::Finish()],
        next_process: next_process, processes: processes, merged: merged, execution_only: false }
        => { k: [Task::FinishInputs(list::size(merged))] };

    #[k::requires(next_process >= list::size(processes))]
    check_execution_allocations: { result: Outcome::Waiting(), k: [Task::Finish()],
        next_process: next_process, processes: processes, merged: merged, execution_only: true }
        => { k: [Task::CheckTails(0, list::size(merged))] };

    #[k::requires(count != list::size(owners))]
    wrong_token_input_count: { result: Outcome::Waiting(), k: [Task::FinishInputs(_)],
        token_inputs_count: count, input_owners: owners }
        => { k: [], result: Outcome::Rejected(Failure::InputTokenOwners()) };

    #[k::requires(count == list::size(owners))]
    check_input_count: { result: Outcome::Waiting(), k: [Task::FinishInputs(execution_size)],
        token_inputs_count: count, input_owners: owners }
        => { k: [Task::CheckTails(0, execution_size)] };

    #[k::requires(index < TailCount(all, process_count, coordinators))]
    check_next_tail: { result: Outcome::Waiting(), k: [Task::CheckTails(index, execution_size)],
        processes: processes, coordinators: coordinators, next_process: process_count, execution_only: all }
        => { k: [CheckTail(list::get(processes, TailProcess(all, index, coordinators)), index, execution_size)] };

    #[k::requires(map::get_or_default(cursors, TailProcess(all, index, coordinators), 0) < size)]
    unconsumed_tail: { result: Outcome::Waiting(), k: [Task::CheckTail(index, size, _)], cursors: cursors,
        coordinators: coordinators, execution_only: all }
        => { k: [], result: Outcome::Rejected(Failure::UnconsumedSteps(
            TailProcess(all, index, coordinators), map::get_or_default(cursors, TailProcess(all, index, coordinators), 0),
            size - map::get_or_default(cursors, TailProcess(all, index, coordinators), 0))) };

    #[k::requires(map::get_or_default(cursors, TailProcess(all, index, coordinators), 0) >= size)]
    advance_tail_check: { result: Outcome::Waiting(), k: [Task::CheckTail(index, size, execution_size)], cursors: cursors,
        coordinators: coordinators, execution_only: all }
        => { k: [Task::CheckTails(index + 1, execution_size)] };

    #[k::requires(index >= TailCount(false, process_count, coordinators))]
    checked_tails: { result: Outcome::Waiting(), k: [Task::CheckTails(index, execution_size)],
        coordinators: coordinators, next_process: process_count, execution_only: false }
        => { k: [Task::FinalizeUtxos(0, execution_size)] };

    #[k::requires(index >= TailCount(true, count, coordinators))]
    execution_complete: { result: Outcome::Waiting(), k: [Task::CheckTails(index, _)],
        coordinators: coordinators, next_process: count, execution_only: true, merged: merged }
        => { k: [], result: Outcome::ExecutionAccepted(merged) };

    #[k::requires(slot < list::size(utxos))]
    finalize_next_utxo: { result: Outcome::Waiting(), k: [Task::FinalizeUtxos(slot, execution_size)], utxos: utxos }
        => { k: [Task::ReadUtxoTail(slot, list::get(utxos, slot), execution_size)] };

    read_utxo_tail: { result: Outcome::Waiting(), k: [Task::ReadUtxoTail(slot, process, execution_size)],
        processes: processes, cursors: cursors, registrations: registrations }
        => { k: [Task::UtxoTail(slot, process, map::get_or_default(cursors, process, 0),
            Remaining(list::get(processes, process), map::get_or_default(cursors, process, 0)),
            map::get_or_default(registrations, process, []), execution_size)] };

    consumed_utxo_tail: { result: Outcome::Waiting(), k: [Task::UtxoTail(_, process, cursor, [_, remaining @ ..], [], _)] }
        => { k: [], result: Outcome::Rejected(Failure::UnconsumedSteps(process, cursor, list::size(remaining) + 1)) };

    skip_consumed_utxo: { result: Outcome::Waiting(), k: [Task::UtxoTail(slot, _, _, [], [], execution_size)], merged: merged }
        => { k: [Task::FinalizeUtxos(slot + 1, execution_size)],
            merged: list::concat(merged, list::item(Event::SkipConsumed())) };

    #[k::requires(slot > 4294967295)]
    too_many_utxos: { result: Outcome::Waiting(), k: [Task::UtxoTail(slot, _, _, [Event::GetStorage(_)], [_, ..], _)] }
        => { k: [], result: Outcome::Rejected(Failure::TooManyUtxos()) };

    #[k::requires(slot <= 4294967295)]
    store_output_utxo: { result: Outcome::Waiting(),
        k: [Task::UtxoTail(slot, _, _, [getter @ Event::GetStorage(storage)], [method, rest @ ..], execution_size)],
        merged: merged, outputs: outputs }
        => { k: [Task::EmitAbi(list::concat(list::item(method), rest), slot, execution_size)],
            merged: list::concat(merged, list::item(getter)),
            outputs: list::concat(outputs, list::item(OutputUtxo::OutputUtxo(slot, storage, list::concat(list::item(method), rest)))) };

    #[k::rule(owise)]
    missing_utxo_storage_read: { result: Outcome::Waiting(), k: [Task::UtxoTail(_, process, _, remaining, [_, ..], _)] }
        => { k: [], result: Outcome::Rejected(Failure::MissingStorageRead(process, list::size(remaining))) };

    emit_abi_read: { result: Outcome::Waiting(), k: [Task::EmitAbi([method, rest @ ..], slot, execution_size)], merged: merged }
        => { k: [Task::EmitAbi(rest, slot, execution_size)], merged: list::concat(merged, list::item(Event::ReadAbi(method))) };

    utxo_abi_done: { result: Outcome::Waiting(), k: [Task::EmitAbi([], slot, execution_size)] }
        => { k: [Task::FinalizeUtxos(slot + 1, execution_size)] };

    #[k::requires(slot >= list::size(utxos))]
    utxos_final: { result: Outcome::Waiting(), k: [Task::FinalizeUtxos(slot, execution_size)], utxos: utxos }
        => { k: [Task::FinalizeTokens(0, execution_size)] };

    #[k::requires(slot < list::size(tokens))]
    finalize_next_token: { result: Outcome::Waiting(), k: [Task::FinalizeTokens(slot, execution_size)], tokens: tokens }
        => { k: [Task::FinalizeToken(slot, list::get(tokens, slot), execution_size)] };

    #[k::requires(slot < list::size(owners))]
    finalize_input_token: { result: Outcome::Waiting(), k: [Task::FinalizeToken(slot, process, execution_size)], input_owners: owners }
        => { k: [Task::TokenInput(slot, process, list::get(owners, slot), execution_size)] };

    #[k::requires(slot >= list::size(owners))]
    finalize_minted_token: { result: Outcome::Waiting(), k: [Task::FinalizeToken(slot, process, execution_size)], input_owners: owners }
        => { k: [Task::ReadTokenTail(slot, process, -1, execution_size)] };

    #[k::requires(owner < 0 || owner >= list::size(inputs))]
    invalid_token_owner: { result: Outcome::Waiting(), k: [Task::TokenInput(_, _, owner, _)], inputs: inputs }
        => { k: [], result: Outcome::Rejected(Failure::InputTokenOwners()) };

    #[k::requires(!(owner < 0 || owner >= list::size(inputs)))]
    read_token_setter: { result: Outcome::Waiting(), k: [Task::TokenInput(slot, process, owner, execution_size)],
        inputs: inputs, processes: processes }
        => { k: [TokenSetter(list::get(processes, process), slot, process, owner, execution_size)] };

    retain_token_input: { result: Outcome::Waiting(),
        k: [Task::TokenSetter(Event::SetStorage(StorageKind::Token(_), storage, _), slot, process, owner, execution_size)],
        input_tokens: input_tokens }
        => { k: [Task::ReadTokenTail(slot, process, owner, execution_size)],
            input_tokens: list::concat(input_tokens, list::item(InputToken::InputToken(owner, storage))) };

    read_token_tail: { result: Outcome::Waiting(), k: [Task::ReadTokenTail(slot, process, initial_owner, execution_size)],
        processes: processes, cursors: cursors, destinations: destinations }
        => { k: [Task::TokenTail(slot, process, Remaining(list::get(processes, process), map::get_or_default(cursors, process, 0)),
            map::get_or_default(destinations, process, initial_owner), execution_size)] };

    missing_token_owner: { result: Outcome::Waiting(), k: [Task::TokenTail(_, _, [Event::GetTokenStorage(_, _)], -1, _)] }
        => { k: [], result: Outcome::Rejected(Failure::DetachedOutputToken()) };

    #[k::requires(owner > 4294967295)]
    too_many_utxo_owners: { result: Outcome::Waiting(), k: [Task::TokenTail(_, _, [Event::GetTokenStorage(_, _)], owner, _)] }
        => { k: [], result: Outcome::Rejected(Failure::TooManyUtxos()) };

    #[k::requires(owner >= 0 && owner <= 4294967295 && slot > 4294967295)]
    too_many_tokens: { result: Outcome::Waiting(), k: [Task::TokenTail(slot, _, [Event::GetTokenStorage(_, _)], owner, _)] }
        => { k: [], result: Outcome::Rejected(Failure::TooManyTokens()) };

    #[k::requires(owner >= 0 && owner <= 4294967295 && slot <= 4294967295)]
    store_token_output: { result: Outcome::Waiting(),
        k: [Task::TokenTail(slot, _, [getter @ Event::GetTokenStorage(_, storage)], owner, execution_size)],
        output_tokens: outputs, merged: merged }
        => { k: [Task::FinalizeTokens(slot + 1, execution_size)],
            output_tokens: list::concat(outputs, list::item(OutputToken::OutputToken(slot, owner, storage))),
            merged: list::concat(merged, list::item(getter)) };

    #[k::rule(owise)]
    missing_token_storage_read: { result: Outcome::Waiting(), k: [Task::TokenTail(_, process, remaining, _, _)] }
        => { k: [], result: Outcome::Rejected(Failure::MissingStorageRead(process, list::size(remaining))) };

    #[k::requires(slot >= list::size(tokens))]
    tokens_final: { result: Outcome::Waiting(), k: [Task::FinalizeTokens(slot, execution_size)], tokens: tokens }
        => { k: [Task::Finalize(0, execution_size)] };

    #[k::requires(process < list::size(coordinators))]
    finalize_coordinator: { result: Outcome::Waiting(), k: [Task::Finalize(process, execution_size)],
        merged: merged, coordinators: coordinators }
        => { k: [Task::Finalize(process + 1, execution_size)],
            merged: list::concat(merged, list::item(Event::FinalizeCoordinator())) };

    #[k::requires(process >= list::size(coordinators))]
    transaction_finished: { result: Outcome::Waiting(), k: [Task::Finalize(process, execution_size)],
        merged: merged, coordinators: coordinators, utxos: utxos, tokens: tokens,
        entry: entry, inputs: inputs, outputs: outputs, input_tokens: input_tokens, output_tokens: output_tokens, signers: signers }
        => { k: [], result: Outcome::TransactionAccepted(
            list::concat(merged, list::item(Event::FinishTransaction())), execution_size, coordinators, utxos, tokens,
            Statement::Statement(entry, inputs, outputs, input_tokens, output_tokens, signers)) };

}

#[k::end(finished)]
pub fn transaction_accepted(
    k::cells! { result: k::configuration::Cell(Outcome::TransactionAccepted(_, _, _, _, _, _)), .. }: CoordinatorScheduler,
) {
}

#[k::end(finished)]
pub fn execution_accepted(
    k::cells! { result: k::configuration::Cell(Outcome::ExecutionAccepted(_)), .. }: CoordinatorScheduler,
) {
}

#[k::end(finished)]
pub fn rejected(
    k::cells! { result: k::configuration::Cell(Outcome::Rejected(_)), .. }: CoordinatorScheduler,
) {
}
