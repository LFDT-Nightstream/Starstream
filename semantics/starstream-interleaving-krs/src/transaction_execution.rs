//! Replay execution actions and completion checks from a transaction checkpoint.

use crate::token_attach::{
    Attach, AttachmentCheckpoint, AttachmentPhase, AttachmentResult, EnterAttach,
    Handle as AttachmentHandle, Invocation as AttachmentInvocation, ReplayHandle,
    Result as AttachmentOutcome, State as AttachmentState,
};
use crate::{Phase, TransactionPhase, ValidStorage};
use k::builtin::{Bool, Int, KSequence, List, Map, Set, kequal, list, map, set};

k::sorts! {
    ExecutionCheckpoint;
    ExecutionProgram: k::KItem;
    ExecutionStep: ExecutionProgram;
    ExecutionOutcome;
    InvocationPhase;
    InvocationKind;
    ExecutionInstance;
    ExecutionFrame;
    ExecutionBinding;
    ExecutionResolution;
    ExecutionAbi;
    ExecutionEntry;
    ExecutionResources;
    ExecutionInputReadiness;
}

#[k::constructors(sort = InvocationPhase, result = k::KResult, internal)]
pub enum Invocation {
    CtorEnterPending(),
    #[k::symbol("executionInvocationCallEnterPending")]
    CallEnterPending(),
    #[k::symbol("executionInvocationExecuting")]
    Executing(),
    ConstructorExecuting(),
    Registering(),
    EffectHandlerPending(),
    #[k::symbol("executionInvocationEffectHandlerExecuting")]
    EffectHandlerExecuting(),
    EffectResumePending(),
    CallResultPending(),
    NewResourceHandlePending(),
}

#[k::constructors(sort = InvocationKind, result = k::KResult, internal)]
pub enum Kind {
    ProgramCall(),
    ConstructorCall(),
    EffectCall(),
}

#[k::constructors(sort = ExecutionInstance, result = k::KResult, internal)]
pub enum Instance {
    Coord { id: Int },
    Utxo { id: Int },
    Token { id: Int },
}

#[k::constructors(sort = ExecutionBinding, result = k::KResult, internal)]
pub enum Binding {
    #[k::syntax("#executionBinding({holder}, {handle}, {target})")]
    Bound {
        holder: ExecutionInstance,
        handle: Int,
        target: ExecutionInstance,
    },
}

#[k::constructors(sort = ExecutionResolution, result = k::KResult, internal)]
pub enum Resolution {
    Found { target: ExecutionInstance },
    Unbound(),
}

#[k::constructors(sort = ExecutionAbi, result = k::KResult, internal)]
pub enum Abi {
    #[k::syntax("#executionAbi({instance}, {methods})")]
    Enabled {
        instance: ExecutionInstance,
        methods: List<List<Int>>,
    },
}

#[k::constructors(sort = ExecutionFrame, result = k::KResult, internal)]
pub enum Frame {
    #[k::syntax(
        "#executionFrame({kind}, {caller}, {expected_arguments}, {expected_result}, {expected_identity}, {saved_phase}, {saved_effect_head}, {saved_effect_depth})"
    )]
    Call {
        kind: InvocationKind,
        caller: ExecutionInstance,
        expected_arguments: List<Int>,
        expected_result: List<Int>,
        expected_identity: List<List<Int>>,
        saved_phase: InvocationPhase,
        saved_effect_head: List<Int>,
        saved_effect_depth: Int,
    },
}

#[k::constructors(sort = ExecutionCheckpoint, result = k::KResult, internal)]
pub enum Checkpoint {
    #[k::syntax(
        "#executionCheckpoint({phase}, {invocation}, {current}, {effect_head}, {effect_depth}, {instances}, {frames}, {resolver}, {enabled}, {live})"
    )]
    State {
        phase: TransactionPhase,
        invocation: InvocationPhase,
        current: ExecutionInstance,
        effect_head: List<Int>,
        effect_depth: Int,
        instances: List<ExecutionInstance>,
        frames: List<ExecutionFrame>,
        resolver: List<ExecutionBinding>,
        enabled: List<ExecutionAbi>,
        live: Map<ExecutionInstance, Bool>,
    },
}

#[k::constructors(sort = ExecutionEntry, result = k::KResult, internal)]
pub enum Entry {
    #[k::syntax("#noDeclaredExecutionEntry")]
    Absent(),
    #[k::syntax("#declaredExecutionEntry({resource_ids}, {script}, {arguments})")]
    Declared {
        resource_ids: List<Int>,
        script: List<Int>,
        arguments: List<Int>,
    },
}

#[k::constructors(sort = ExecutionResources, result = k::KResult, internal)]
pub enum Resources {
    #[k::syntax("#executionResources({kinds}, {handles})")]
    Args { kinds: Int, handles: List<Int> },
}

#[k::constructors(sort = ExecutionInputReadiness, result = k::KResult, internal)]
pub enum Readiness {
    #[k::syntax(
        "#executionInputReadiness({next_utxo_id}, {declared_utxos}, {last_input_has_abi}, {next_token_id}, {declared_tokens})"
    )]
    Loaded {
        next_utxo_id: Int,
        declared_utxos: Int,
        last_input_has_abi: Bool,
        next_token_id: Int,
        declared_tokens: Int,
    },
}

#[k::constructors(sort = ExecutionProgram, result = k::KResult, internal)]
pub enum Program {
    #[k::syntax("#replayExecution({steps})")]
    Replay { steps: List<ExecutionStep> },
}

#[k::constructors(sort = ExecutionStep, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#callExecutionCoordinator({resources}, {script}, {arguments})")]
    CallCoordinator {
        resources: ExecutionResources,
        script: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#beginExecution({resource_ids}, {script}, {arguments}, {entry}, {loaded})")]
    Begin {
        resource_ids: List<Int>,
        script: List<Int>,
        arguments: List<Int>,
        entry: ExecutionEntry,
        loaded: ExecutionInputReadiness,
    },
    #[k::syntax("#newExecutionUtxo({constructor}, {arguments})")]
    NewUtxo {
        constructor: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#enterExecutionConstructor({constructor}, {arguments})")]
    EnterConstructor {
        constructor: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#mintExecutionToken({constructor}, {arguments})")]
    Mint {
        constructor: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#enterExecutionMint({constructor}, {arguments}, {interface})")]
    EnterMint {
        constructor: List<Int>,
        arguments: List<Int>,
        interface: Int,
    },
    #[k::syntax("#upcastExecutionResource({source}, {destination})")]
    Upcast { source: Int, destination: Int },
    #[k::syntax("#attachExecutionToken({token}, {destination})")]
    Attach { token: Int, destination: Int },
    #[k::syntax("#enterExecutionAttachment({destination}, {interface})")]
    EnterAttach { destination: Int, interface: Int },
    #[k::syntax("#enterExecution({resources}, {identity}, {arguments})")]
    Enter {
        resources: ExecutionResources,
        identity: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#hasExecutionMethod({resource}, {method}, {present})")]
    HasMethod {
        resource: Int,
        method: List<Int>,
        present: Bool,
    },
    #[k::syntax("#callExecutionMethod({handle}, {method}, {arguments})")]
    CallMethod {
        handle: Int,
        method: List<Int>,
        arguments: List<Int>,
    },
    #[k::syntax("#receiveExecutionResource({handle})")]
    ReceiveResource { handle: Int },
    #[k::syntax("#yieldExecutionUtxo")]
    YieldBegin(),
    #[k::syntax("#registerExecutionMethod({method})")]
    RegisterMethod { method: List<Int> },
    #[k::syntax("#returnExecution({result})")]
    Return { result: List<Int> },
    #[k::syntax("#receiveExecutionResult({result})")]
    ReceiveResult { result: List<Int> },
    #[k::syntax("#assertExecutionSigner({key})")]
    AssertSigned { key: Int },
    #[k::syntax("#executionComplete")]
    Complete(),
}

#[k::constructors(sort = ExecutionOutcome, result = k::KResult, internal)]
pub enum Outcome {
    Pending(),
    Advanced {
        state: ExecutionCheckpoint,
    },
    #[k::syntax("#executionAllocated({state}, {next_coordinator_id}, {pending_resources})")]
    Allocated {
        state: ExecutionCheckpoint,
        next_coordinator_id: Int,
        pending_resources: List<Int>,
    },
    #[k::syntax("#executionUtxoAllocated({state}, {next_utxo_id}, {registry})")]
    UtxoAllocated {
        state: ExecutionCheckpoint,
        next_utxo_id: Int,
        registry: Map<ExecutionInstance, List<List<Int>>>,
    },
    #[k::syntax("#executionTokenAllocated({state}, {next_token_id})")]
    TokenAllocated {
        state: ExecutionCheckpoint,
        next_token_id: Int,
    },
    #[k::syntax("#executionTokenEntered({state}, {token}, {interface})")]
    TokenEntered {
        state: ExecutionCheckpoint,
        token: Int,
        interface: Int,
    },
    #[k::syntax("#executionTokenAttached({state}, {owners})")]
    TokenAttached {
        state: ExecutionCheckpoint,
        owners: Map<Int, Int>,
    },
    #[k::syntax("#executionRegistered({state}, {registry})")]
    Registered {
        state: ExecutionCheckpoint,
        registry: Map<ExecutionInstance, List<List<Int>>>,
    },
    Disabled(),
    #[k::syntax(
        "#executionReplayed({state}, {next_coordinator_id}, {next_utxo_id}, {registry}, {next_token_id}, {interfaces}, {owners}, {pending_resources})"
    )]
    Replayed {
        state: ExecutionCheckpoint,
        next_coordinator_id: Int,
        next_utxo_id: Int,
        registry: Map<ExecutionInstance, List<List<Int>>>,
        next_token_id: Int,
        interfaces: Map<Int, Int>,
        owners: Map<Int, Int>,
        pending_resources: List<Int>,
    },
    #[k::syntax("#executionStopped({index})")]
    Stopped {
        index: Int,
    },
}

#[k::configuration]
pub struct TransactionExecution {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub checkpoint: ExecutionCheckpoint,
    #[k::cell]
    pub signers: Set<Int>,
    #[k::cell(name = "nextCoordinatorId", unobservable)]
    pub next_coordinator_id: Int,
    #[k::cell(name = "nextUtxoId", unobservable)]
    pub next_utxo_id: Int,
    #[k::cell(name = "nextTokenId", unobservable)]
    pub next_token_id: Int,
    #[k::cell(name = "tokenInterfaces", unobservable)]
    pub token_interfaces: Map<Int, Int>,
    #[k::cell(name = "tokenOwners", unobservable)]
    pub token_owners: Map<Int, Int>,
    #[k::cell(name = "abiRegistry", unobservable)]
    pub abi_registry: Map<ExecutionInstance, List<List<Int>>>,
    #[k::cell(name = "pendingResources", unobservable)]
    pub pending_resources: List<Int>,
    #[k::cell]
    pub result: ExecutionOutcome,
}

impl TransactionExecution {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] step: ExecutionProgram,
        #[k::config_var(name = "CHECKPOINT")] checkpoint: ExecutionCheckpoint,
        #[k::config_var(name = "SIGNERS", default = set::empty())] signers: Set<Int>,
        #[k::config_var(name = "NEXT_COORDINATOR_ID", default = 0)] next_coordinator_id: Int,
        #[k::config_var(name = "NEXT_UTXO_ID", default = -1)] next_utxo_id: Int,
        #[k::config_var(name = "NEXT_TOKEN_ID", default = -1)] next_token_id: Int,
        #[k::config_var(name = "TOKEN_INTERFACES", default = map::empty())] token_interfaces: Map<
            Int,
            Int,
        >,
        #[k::config_var(name = "TOKEN_OWNERS", default = map::empty())] token_owners: Map<Int, Int>,
        #[k::config_var(name = "ABI_REGISTRY", default = map::empty())] abi_registry: Map<
            ExecutionInstance,
            List<List<Int>>,
        >,
        #[k::config_var(name = "PENDING_RESOURCES", default = [0, 0, 0, 0])]
        pending_resources: List<Int>,
    ) -> Self {
        Self {
            k: k::k![step],
            checkpoint,
            signers,
            next_coordinator_id,
            next_utxo_id,
            next_token_id,
            token_interfaces,
            token_owners,
            abi_registry,
            pending_resources,
            result: Outcome::Pending(),
        }
    }
}

k::rules! {
    for TransactionExecution;
    replay_execution: { k: [Program::Replay(steps)], checkpoint: state, signers, next_coordinator_id, next_utxo_id,
        abi_registry, next_token_id, token_interfaces, token_owners, pending_resources, result: Outcome::Pending() }
        => { k: [], result: Replay(steps, 0, state, signers, next_coordinator_id, next_utxo_id,
            abi_registry, next_token_id, token_interfaces, token_owners, pending_resources) };

    apply_execution_step: { k: [step], checkpoint: state, signers, next_coordinator_id, next_utxo_id,
        abi_registry, next_token_id, token_interfaces, token_owners, pending_resources, result: Outcome::Pending() }
        => { k: [], checkpoint: state, signers, next_coordinator_id, next_utxo_id, abi_registry, next_token_id,
            token_interfaces, token_owners, pending_resources,
            result: Apply(state, step, signers, next_coordinator_id, next_utxo_id, abi_registry, next_token_id,
                token_interfaces, token_owners, pending_resources) }
        where step: ExecutionStep, state: ExecutionCheckpoint;
}

#[k::end(finished)]
pub fn advanced(
    k::cells! { result: k::configuration::Cell(Outcome::Advanced(_)), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn allocated(
    k::cells! { result: k::configuration::Cell(Outcome::Allocated(_, _, _)), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn utxo_allocated(
    k::cells! { result: k::configuration::Cell(Outcome::UtxoAllocated(_, _, _)), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn token_allocated(
    k::cells! { result: k::configuration::Cell(Outcome::TokenAllocated(_, _)), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn token_entered(
    k::cells! { result: k::configuration::Cell(Outcome::TokenEntered(_, _, _)), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn token_attached(
    k::cells! { result: k::configuration::Cell(Outcome::TokenAttached(_, _)), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn registered(
    k::cells! { result: k::configuration::Cell(Outcome::Registered(_, _)), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn disabled(
    k::cells! { result: k::configuration::Cell(Outcome::Disabled()), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn replayed(
    k::cells! { result: k::configuration::Cell(Outcome::Replayed(_, _, _, _, _, _, _, _)), .. }: TransactionExecution,
) {
}

#[k::end(finished)]
pub fn stopped(
    k::cells! { result: k::configuration::Cell(Outcome::Stopped(_)), .. }: TransactionExecution,
) {
}

// The single-step API returns a delta. Only the changed fields replace their
// predecessors. In particular, each Enter consumes its pending resources.
#[k::function(partial)]
fn Replay(
    steps: k::Term<List<ExecutionStep>>,
    index: k::Term<Int>,
    state: k::Term<ExecutionCheckpoint>,
    signers: k::Term<Set<Int>>,
    coord: k::Term<Int>,
    utxo: k::Term<Int>,
    registry: k::Term<Map<ExecutionInstance, List<List<Int>>>>,
    token: k::Term<Int>,
    interfaces: k::Term<Map<Int, Int>>,
    owners: k::Term<Map<Int, Int>>,
    pending: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for Replay;
    replay_finished: ([], _, state, _, coord, utxo, registry, token, interfaces, owners, pending) =>
        Outcome::Replayed(state, coord, utxo, registry, token, interfaces, owners, pending);
    replay_next: ([step, rest @ ..], index, state, signers, coord, utxo, registry, token, interfaces, owners, pending) =>
        Resume(Apply(state, step, signers, coord, utxo, registry, token, interfaces, owners, pending),
            rest, index, signers, coord, utxo, registry, token, interfaces, owners, AfterStepPending(step, pending));
}

#[k::function(total)]
fn AfterStepPending(
    step: k::Term<ExecutionStep>,
    pending: k::Term<List<Int>>,
) -> k::Term<List<Int>>;

k::equations! {
    for AfterStepPending;
    clear_on_enter: (Step::Enter(_, _, _), _) => [0, 0, 0, 0];
    #[k::equation(owise)]
    retain_pending: (_, pending) => pending;
}

#[k::function(partial)]
fn Resume(
    result: k::Term<ExecutionOutcome>,
    rest: k::Term<List<ExecutionStep>>,
    index: k::Term<Int>,
    signers: k::Term<Set<Int>>,
    coord: k::Term<Int>,
    utxo: k::Term<Int>,
    registry: k::Term<Map<ExecutionInstance, List<List<Int>>>>,
    token: k::Term<Int>,
    interfaces: k::Term<Map<Int, Int>>,
    owners: k::Term<Map<Int, Int>>,
    pending: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for Resume;
    stop_on_disabled: (Outcome::Disabled(), _, index, _, _, _, _, _, _, _, _) => Outcome::Stopped(index);
    advanced_step: (Outcome::Advanced(state), rest, index, signers, coord, utxo, registry, token, interfaces, owners, pending) =>
        Replay(rest, index + 1, state, signers, coord, utxo, registry, token, interfaces, owners, pending);
    allocated_coord: (Outcome::Allocated(state, coord, pending), rest, index, signers, _, utxo, registry, token, interfaces, owners, _) =>
        Replay(rest, index + 1, state, signers, coord, utxo, registry, token, interfaces, owners, pending);
    allocated_utxo: (Outcome::UtxoAllocated(state, utxo, registry), rest, index, signers, coord, _, _, token, interfaces, owners, pending) =>
        Replay(rest, index + 1, state, signers, coord, utxo, registry, token, interfaces, owners, pending);
    allocated_token: (Outcome::TokenAllocated(state, token), rest, index, signers, coord, utxo, registry, _, interfaces, owners, pending) =>
        Replay(rest, index + 1, state, signers, coord, utxo, registry, token, interfaces, owners, pending);
    entered_token: (Outcome::TokenEntered(state, id, interface), rest, index, signers, coord, utxo, registry, token, interfaces, owners, pending) =>
        Replay(rest, index + 1, state, signers, coord, utxo, registry, token, map::update(interfaces, id, interface), owners, pending);
    attached_token: (Outcome::TokenAttached(state, owners), rest, index, signers, coord, utxo, registry, token, interfaces, _, pending) =>
        Replay(rest, index + 1, state, signers, coord, utxo, registry, token, interfaces, owners, pending);
    registered_method: (Outcome::Registered(state, registry), rest, index, signers, coord, utxo, _, token, interfaces, owners, pending) =>
        Replay(rest, index + 1, state, signers, coord, utxo, registry, token, interfaces, owners, pending);
}

#[k::function(partial)]
fn Apply(
    state: k::Term<ExecutionCheckpoint>,
    step: k::Term<ExecutionStep>,
    signers: k::Term<Set<Int>>,
    next_coordinator_id: k::Term<Int>,
    next_utxo_id: k::Term<Int>,
    abi_registry: k::Term<Map<ExecutionInstance, List<List<Int>>>>,
    next_token_id: k::Term<Int>,
    token_interfaces: k::Term<Map<Int, Int>>,
    token_owners: k::Term<Map<Int, Int>>,
    pending_resources: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for Apply;

    #[k::requires(next_coordinator_id > 0 && list::size(frames) > 0 && ValidStorage(arguments)
        && ValidResources(resources)
        && (kequal::eq(invocation, Invocation::Executing()) || kequal::eq(invocation, Invocation::EffectHandlerExecuting())))]
    call_coordinator: (state @ Checkpoint::State(Phase::Running(), invocation, caller @ Instance::Coord(_),
        _, _, _, frames, resolver, _, _), Step::CallCoordinator(resources, script, arguments), _, next_coordinator_id, _, _, _, _, _, _) =>
        ResolveCallResources(state, caller, resolver, resources, next_coordinator_id, script, arguments);

    #[k::requires(next_coordinator_id > 0 && last_input_has_abi && next_utxo_id == declared_utxos
        && ValidStorage(arguments) && ValidEntryResources(resource_ids, next_utxo_id, next_token_id)
        && EntryMatches(entry, resource_ids, script, arguments, next_token_id, declared_tokens))]
    begin_execution: (state @ Checkpoint::State(Phase::Loading(), _, _, _, _, _, _, _, _, _),
        Step::Begin(resource_ids, script, arguments, entry, Readiness::Loaded(next_utxo_id, declared_utxos, last_input_has_abi,
            next_token_id, declared_tokens)), _, next_coordinator_id, _, _, _, _, _, _) =>
        AllocateCoordinator(state, next_coordinator_id, script, arguments, resource_ids);

    #[k::requires(next_utxo_id >= 0 && list::size(frames) > 0 && ValidStorage(arguments)
        && (kequal::eq(invocation, Invocation::Executing()) || kequal::eq(invocation, Invocation::EffectHandlerExecuting())))]
    new_utxo: (Checkpoint::State(Phase::Running(), invocation, caller @ Instance::Coord(_),
        head, depth, instances, frames, resolver, enabled, live),
        Step::NewUtxo(constructor, arguments), _, _, next_utxo_id, registry, _, _, _, _) =>
        Outcome::UtxoAllocated(Checkpoint::State(Phase::Running(), Invocation::CtorEnterPending(),
            Instance::Utxo(next_utxo_id), head, 0, list::concat(instances, list::item(Instance::Utxo(next_utxo_id))),
            list::concat(frames, list::item(Frame::Call(Kind::ConstructorCall(), caller, arguments,
                [0, 0, 0, 0], list::item(constructor), invocation, head, depth))), resolver,
            list::concat(enabled, list::item(Abi::Enabled(Instance::Utxo(next_utxo_id), []))),
            map::update(live, Instance::Utxo(next_utxo_id), true)), next_utxo_id + 1,
            map::update(registry, Instance::Utxo(next_utxo_id), list::empty()));

    #[k::requires(ValidStorage(arguments) && kequal::eq(arguments, expected_arguments)
        && kequal::eq(constructor, expected_constructor))]
    enter_constructor: (Checkpoint::State(Phase::Running(), Invocation::CtorEnterPending(), current @ Instance::Utxo(_),
        head, depth, instances, [prior @ .., frame @ Frame::Call(Kind::ConstructorCall(), _,
            expected_arguments, _, [expected_constructor], _, _, _)], resolver, enabled, live),
        Step::EnterConstructor(constructor, arguments), _, _, _, _, _, _, _, _) =>
        Outcome::Advanced(Checkpoint::State(Phase::Running(), Invocation::ConstructorExecuting(), current,
            head, depth, instances, list::concat(prior, list::item(frame)), resolver, enabled, live));

    #[k::requires(ValidStorage(arguments) && ValidResources(resources) && kequal::eq(arguments, expected_arguments)
        && kequal::eq(identity, expected_identity))]
    enter_call: (Checkpoint::State(Phase::Running(), Invocation::CallEnterPending(), current, head,
        depth, instances, [prior @ .., Frame::Call(Kind::ProgramCall(), caller, expected_arguments,
            expected_result, [expected_identity], saved_phase, saved_head, saved_depth)], resolver, enabled, live),
        Step::Enter(resources, identity, arguments), _, _, _, _, _, _, _, pending_resources) =>
        EnterWithResources(Checkpoint::State(Phase::Running(), Invocation::Executing(), current, head,
            depth, instances, list::concat(prior, list::item(Frame::Call(Kind::ProgramCall(), caller,
                expected_arguments, expected_result, list::item(expected_identity), saved_phase,
                saved_head, saved_depth))), resolver, enabled, live), resources, pending_resources);

    #[k::requires(list::size(frames) > 0 && GuestExecuting(invocation))]
    has_method: (state @ Checkpoint::State(Phase::Running(), invocation, current, _, _, _, frames, resolver, enabled, _),
        Step::HasMethod(resource, method, present), _, _, _, _, _, _, _, _) =>
        CheckHasMethod(state, ResolveHandle(resolver, current, resource), enabled, method, present);

    #[k::requires((kequal::eq(invocation, Invocation::Executing()) || kequal::eq(invocation, Invocation::EffectHandlerExecuting()))
        && ValidStorage(arguments) && list::size(frames) > 0)]
    call_method: (Checkpoint::State(Phase::Running(), invocation, Instance::Coord(caller), head,
        depth, instances, frames, resolver, enabled, live), Step::CallMethod(handle, method, arguments), _, _, _, _, _, _, _, _) =>
        DispatchUtxo(ResolveHandle(resolver, Instance::Coord(caller), handle),
            Checkpoint::State(Phase::Running(), invocation, Instance::Coord(caller), head, depth,
                instances, frames, resolver, enabled, live),
            method, arguments);

    #[k::requires((kequal::eq(invocation, Invocation::Executing()) || kequal::eq(invocation, Invocation::ConstructorExecuting())
            || kequal::eq(invocation, Invocation::Registering()))
        && ValidStorage(result) && ReturnValueAllowed(kind, caller, current, expected_result, result))]
    return_value: (Checkpoint::State(Phase::Running(), invocation, current, head, 0, instances,
        [prior @ .., Frame::Call(kind, caller, arguments, expected_result, identity, saved_phase, saved_head, saved_depth)],
        resolver, enabled, live), Step::Return(result), _, _, _, _, _, _, _, _) =>
        Outcome::Advanced(Checkpoint::State(Phase::Running(), AfterReturnPhase(kind, caller), caller,
            head, saved_depth, instances, AfterReturnFrames(caller, prior,
                Frame::Call(kind, caller, arguments, result, identity, saved_phase, saved_head, saved_depth)),
            resolver, enabled, AfterReturnLive(current, enabled, live)));

    #[k::requires(ValidStorage(result) && kequal::eq(caller, current)
        && kequal::eq(expected_result, result) && ReceivesCallResult(current))]
    receive_call_result: (Checkpoint::State(Phase::Running(), Invocation::CallResultPending(), current,
        head, depth, [instances @ .., _], [frames @ .., Frame::Call(_, caller, _, expected_result, _,
            saved_phase, _, _)], resolver, enabled, live), Step::ReceiveResult(result), _, _, _, _, _, _, _, _) =>
        Outcome::Advanced(Checkpoint::State(Phase::Running(), saved_phase, caller, head, depth,
            instances, frames, resolver, enabled, live));

    #[k::requires(list::size(frames) > 0 && GuestExecuting(invocation) && set::contains(key, signers))]
    assert_signed_by: (state @ Checkpoint::State(Phase::Running(), invocation, _, _, _, _, frames, _, _, _),
        Step::AssertSigned(key), signers, _, _, _, _, _, _, _) => Outcome::Advanced(state);

    execution_complete: (state @ Checkpoint::State(Phase::Running(), _, Instance::Coord(_), _, _, _, [], _, _, _),
        Step::Complete(), _, _, _, _, _, _, _, _) => Outcome::Advanced(state);

    #[k::requires(kequal::eq(caller, current) && ReceivesCallResult(current) &&
        kequal::eq(ResolveHandle(resolver, current, handle), Resolution::Unbound()))]
    receive_resource: (Checkpoint::State(Phase::Running(), Invocation::NewResourceHandlePending(), current,
        head, depth, [instances @ .., target], [frames @ .., Frame::Call(_, caller, _, _, _, saved_phase, _, _)],
        resolver, enabled, live), Step::ReceiveResource(handle), _, _, _, _, _, _, _, _) =>
        Outcome::Advanced(Checkpoint::State(Phase::Running(), saved_phase, current, head, depth,
            instances, frames, list::concat(resolver, list::item(Binding::Bound(current, handle, target))),
            enabled, live));

    #[k::requires(list::size(frames) > 0)]
    yield_begin: (Checkpoint::State(Phase::Running(), Invocation::Executing(),
        current @ Instance::Utxo(_), head, 0, instances, frames, resolver, enabled, live),
        Step::YieldBegin(), _, _, _, registry, _, _, _, _) =>
        Outcome::Registered(Checkpoint::State(Phase::Running(), Invocation::Registering(),
            current, head, 0, instances, frames, resolver, SetEnabled(enabled, current, []), live),
            map::update(registry, current, list::empty()));

    #[k::requires(list::size(frames) > 0 && map::in_keys(current, registry)
        && list::size(map::get_or_default(registry, current, list::empty())) < 255
        && (kequal::eq(invocation, Invocation::ConstructorExecuting()) || kequal::eq(invocation, Invocation::Registering())))]
    register_method: (Checkpoint::State(Phase::Running(), invocation, current @ Instance::Utxo(_),
        head, depth, instances, frames, resolver, enabled, live), Step::RegisterMethod(method), _, _, _, registry, _, _, _, _) =>
        Outcome::Registered(Checkpoint::State(Phase::Running(), Invocation::Registering(), current,
            head, depth, instances, frames, resolver, SetEnabled(enabled, current,
                AddEnabled(EnabledMethods(enabled, current), method)), live),
            map::update(registry, current, list::concat(map::get_or_default(registry, current, list::empty()),
                list::item(method))));

    #[k::requires(next_token_id >= 0 && list::size(frames) > 0 && ValidStorage(arguments)
        && (kequal::eq(invocation, Invocation::Executing()) || kequal::eq(invocation, Invocation::EffectHandlerExecuting())))]
    mint: (Checkpoint::State(Phase::Running(), invocation, caller @ Instance::Coord(_),
        head, depth, instances, frames, resolver, enabled, live),
        Step::Mint(constructor, arguments), _, _, _, _, next_token_id, _, _, _) =>
        Outcome::TokenAllocated(Checkpoint::State(Phase::Running(), Invocation::CtorEnterPending(),
            Instance::Token(next_token_id), head, 0, list::concat(instances, list::item(Instance::Token(next_token_id))),
            list::concat(frames, list::item(Frame::Call(Kind::ConstructorCall(), caller, arguments,
                [0, 0, 0, 0], list::item(constructor), invocation, head, depth))), resolver,
            enabled, live), next_token_id + 1);

    #[k::requires(ValidStorage(arguments) && kequal::eq(arguments, expected_arguments)
        && kequal::eq(constructor, expected_constructor))]
    enter_mint: (Checkpoint::State(Phase::Running(), Invocation::CtorEnterPending(), Instance::Token(token),
        head, depth, instances, [prior @ .., frame @ Frame::Call(Kind::ConstructorCall(), _,
            expected_arguments, _, [expected_constructor], _, _, _)], resolver, enabled, live),
        Step::EnterMint(constructor, arguments, interface), _, _, _, _, _, _, _, _) =>
        Outcome::TokenEntered(Checkpoint::State(Phase::Running(), Invocation::ConstructorExecuting(),
            Instance::Token(token), head, depth, instances, list::concat(prior, list::item(frame)),
            resolver, enabled, live), token, interface);

    #[k::requires(list::size(frames) > 0 && GuestExecuting(invocation))]
    upcast: (state @ Checkpoint::State(Phase::Running(), invocation, current, _, _, _, frames, resolver, _, _),
        Step::Upcast(source, destination), _, _, _, _, _, _, _, _) =>
        BindUpcast(state, ResolveHandle(resolver, current, source), ResolveHandle(resolver, current, destination), destination);

    attach: (state, Step::Attach(token, destination), _, _, _, _, _, interfaces, owners, _) =>
        ScheduleAttachment(state, Attach(ProjectAttachment(state, interfaces, owners), token, destination));

    enter_attach: (state, Step::EnterAttach(destination, interface), _, _, _, _, _, interfaces, owners, _) =>
        OpenAttachment(state, destination, EnterAttach(ProjectAttachment(state, interfaces, owners), destination, interface));

    #[k::equation(owise)]
    disabled_step: (_, _, _, _, _, _, _, _, _, _) => Outcome::Disabled();
}

#[k::function(total)]
fn ProjectAttachment(
    state: k::Term<ExecutionCheckpoint>,
    interfaces: k::Term<Map<Int, Int>>,
    owners: k::Term<Map<Int, Int>>,
) -> k::Term<AttachmentCheckpoint>;

k::equations! {
    for ProjectAttachment;
    project: (Checkpoint::State(phase, invocation, current, _, depth, instances, frames, resolver, _, _),
        interfaces, owners) =>
        AttachmentState::Checkpoint(phase, AttachmentPhaseFor(invocation), current,
            list::size(frames), instances, depth, AttachmentResolver(resolver), interfaces, owners);
}

#[k::function(total)]
fn AttachmentPhaseFor(invocation: k::Term<InvocationPhase>) -> k::Term<AttachmentPhase>;

k::equations! {
    for AttachmentPhaseFor;
    attachment_executing: (Invocation::Executing()) => AttachmentInvocation::Executing();
    attachment_handler_executing: (Invocation::EffectHandlerExecuting()) => AttachmentInvocation::EffectHandlerExecuting();
    call_enter_pending: (Invocation::CallEnterPending()) => AttachmentInvocation::CallEnterPending();
    #[k::equation(owise)]
    other: (_) => AttachmentInvocation::Other();
}

#[k::function(total)]
fn AttachmentResolver(
    resolver: k::Term<List<ExecutionBinding>>,
) -> k::Term<Map<ReplayHandle, ExecutionInstance>>;

k::equations! {
    for AttachmentResolver;
    attachment_resolver_empty: ([]) => map::empty();
    attachment_resolver_remaining: ([Binding::Bound(holder, handle, target), rest @ ..]) =>
        map::update(AttachmentResolver(rest), AttachmentHandle::Key(holder, handle), target);
}

// The reduced facet owns admission and the new owner. The full execution frame
// carries the original caller state used by Return and ReceiveResult.
#[k::function(total)]
fn ScheduleAttachment(
    state: k::Term<ExecutionCheckpoint>,
    attachment: k::Term<AttachmentResult>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for ScheduleAttachment;
    scheduled: (Checkpoint::State(phase, invocation, caller, head, depth, _, frames, resolver, enabled, live),
        AttachmentOutcome::Advanced(AttachmentState::Checkpoint(_, AttachmentInvocation::CallEnterPending(),
            current @ Instance::Token(_), _, instances, local_depth, _, _, owners))) =>
        Outcome::TokenAttached(Checkpoint::State(phase, Invocation::CallEnterPending(), current, head,
            local_depth, instances,
            list::concat(frames, list::item(Frame::Call(Kind::ProgramCall(), caller, [0, 0, 0, 0],
                [0, 0, 0, 0], [], invocation, head, depth))), resolver, enabled, live), owners);
    #[k::equation(owise)]
    not_scheduled: (_, _) => Outcome::Disabled();
}

#[k::function(partial)]
fn OpenAttachment(
    state: k::Term<ExecutionCheckpoint>,
    destination: k::Term<Int>,
    attachment: k::Term<AttachmentResult>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for OpenAttachment;
    entered: (state, destination, AttachmentOutcome::Advanced(AttachmentState::Checkpoint(_,
        AttachmentInvocation::Executing(), current, _, _, _, resolver, _, _))) =>
        AppendAttachmentAlias(state, destination, map::get(resolver, AttachmentHandle::Key(current, destination)));
    #[k::equation(owise)]
    not_entered: (_, _, _) => Outcome::Disabled();
}

#[k::function(
    total,
    underspecified = "only called from OpenAttachment with Utxo owner produced by EnterAttach"
)]
fn AppendAttachmentAlias(
    state: k::Term<ExecutionCheckpoint>,
    destination: k::Term<Int>,
    owner: k::Term<ExecutionInstance>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for AppendAttachmentAlias;
    bound: (Checkpoint::State(phase, _, current, head, depth, instances, frames, resolver, enabled, live),
        destination, owner @ Instance::Utxo(_)) =>
        Outcome::Advanced(Checkpoint::State(phase, Invocation::Executing(), current, head, depth, instances, frames,
            list::concat(resolver, list::item(Binding::Bound(current, destination, owner))), enabled, live));
}

#[k::function(total)]
fn BindUpcast(
    state: k::Term<ExecutionCheckpoint>,
    source: k::Term<ExecutionResolution>,
    destination: k::Term<ExecutionResolution>,
    handle: k::Term<Int>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for BindUpcast;

    bind_fresh_alias: (Checkpoint::State(phase, invocation, current, head, depth, instances, frames,
        resolver, enabled, live), Resolution::Found(target), Resolution::Unbound(), handle) =>
        Outcome::Advanced(Checkpoint::State(phase, invocation, current, head, depth, instances, frames,
            list::concat(resolver, list::item(Binding::Bound(current, handle, target))), enabled, live));

    #[k::equation(owise)]
    unavailable_alias: (_, _, _, _) => Outcome::Disabled();
}

#[k::function(total)]
fn GuestExecuting(invocation: k::Term<InvocationPhase>) -> k::Term<Bool>;

k::equations! {
    for GuestExecuting;
    executing: (Invocation::Executing()) => true;
    constructor_executing: (Invocation::ConstructorExecuting()) => true;
    registering: (Invocation::Registering()) => true;
    handler_executing: (Invocation::EffectHandlerExecuting()) => true;
    #[k::equation(owise)]
    pending_invocation: (_) => false;
}

#[k::function(total)]
fn DispatchUtxo(
    target: k::Term<ExecutionResolution>,
    state: k::Term<ExecutionCheckpoint>,
    method: k::Term<List<Int>>,
    arguments: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for DispatchUtxo;
    #[k::requires(map::get_or_default(live, Instance::Utxo(slot), false)
        && list::contains(method, EnabledMethods(enabled, Instance::Utxo(slot))))]
    live_enabled_target: (Resolution::Found(Instance::Utxo(slot)), Checkpoint::State(phase, invocation, caller,
        head, depth, instances, frames, resolver, enabled, live), method, arguments) =>
        Outcome::Advanced(Checkpoint::State(phase, Invocation::CallEnterPending(), Instance::Utxo(slot),
            head, 0, list::concat(instances, list::item(Instance::Utxo(slot))),
            list::concat(frames, list::item(Frame::Call(Kind::ProgramCall(), caller, arguments,
                [0, 0, 0, 0], list::item(method), invocation, head, depth))),
            resolver, enabled, live));

    #[k::equation(owise)]
    unavailable_target: (_, _, _, _) => Outcome::Disabled();
}

#[k::function(total)]
fn ReturnValueAllowed(
    kind: k::Term<InvocationKind>,
    caller: k::Term<ExecutionInstance>,
    current: k::Term<ExecutionInstance>,
    expected: k::Term<List<Int>>,
    actual: k::Term<List<Int>>,
) -> k::Term<Bool> {
    if kequal::eq(kind, Kind::ConstructorCall()) {
        kequal::eq(expected, actual)
    } else {
        kequal::eq(kind, Kind::ProgramCall())
            && ProgramReturnValueAllowed(caller, current, expected, actual)
    }
}

#[k::function(total)]
fn ProgramReturnValueAllowed(
    caller: k::Term<ExecutionInstance>,
    current: k::Term<ExecutionInstance>,
    expected: k::Term<List<Int>>,
    actual: k::Term<List<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for ProgramReturnValueAllowed;
    token_return: (_, Instance::Token(_), expected, actual) => kequal::eq(expected, actual);
    #[k::equation(owise)]
    other_return: (caller, _, expected, actual) =>
        !kequal::eq(caller, Instance::Coord(0)) || kequal::eq(expected, actual);
}

#[k::function(total)]
fn AfterReturnPhase(
    kind: k::Term<InvocationKind>,
    caller: k::Term<ExecutionInstance>,
) -> k::Term<InvocationPhase> {
    if kequal::eq(caller, Instance::Coord(0)) {
        Invocation::Executing()
    } else if kequal::eq(kind, Kind::ConstructorCall()) {
        Invocation::NewResourceHandlePending()
    } else {
        Invocation::CallResultPending()
    }
}

#[k::function(total)]
fn AfterReturnFrames(
    caller: k::Term<ExecutionInstance>,
    prior: k::Term<List<ExecutionFrame>>,
    frame: k::Term<ExecutionFrame>,
) -> k::Term<List<ExecutionFrame>> {
    if kequal::eq(caller, Instance::Coord(0)) {
        prior
    } else {
        list::concat(prior, list::item(frame))
    }
}

#[k::function(total)]
fn AfterReturnLive(
    current: k::Term<ExecutionInstance>,
    enabled: k::Term<List<ExecutionAbi>>,
    live: k::Term<Map<ExecutionInstance, Bool>>,
) -> k::Term<Map<ExecutionInstance, Bool>>;

k::equations! {
    for AfterReturnLive;
    update_utxo: (Instance::Utxo(slot), enabled, live) =>
        map::update(live, Instance::Utxo(slot), list::size(EnabledMethods(enabled, Instance::Utxo(slot))) > 0);
    #[k::equation(owise)]
    leave_live: (_, _, live) => live;
}

#[k::function(total)]
fn EnabledMethods(
    enabled: k::Term<List<ExecutionAbi>>,
    target: k::Term<ExecutionInstance>,
) -> k::Term<List<List<Int>>>;

k::equations! {
    for EnabledMethods;
    active_abi: ([Abi::Enabled(instance, methods), rest @ ..], target) =>
        MatchAbi(instance, target, methods, rest);
    no_abi: ([], _) => list::empty();
}

#[k::function(total)]
fn AddEnabled(
    methods: k::Term<List<List<Int>>>,
    method: k::Term<List<Int>>,
) -> k::Term<List<List<Int>>> {
    if list::contains(method, methods) {
        methods
    } else {
        list::concat(methods, list::item(method))
    }
}

#[k::function(total)]
fn SetEnabled(
    abis: k::Term<List<ExecutionAbi>>,
    target: k::Term<ExecutionInstance>,
    methods: k::Term<List<List<Int>>>,
) -> k::Term<List<ExecutionAbi>>;

k::equations! {
    for SetEnabled;
    update_enabled: ([first @ Abi::Enabled(instance, _), rest @ ..], target, methods) =>
        UpdateEnabledEntry(first, instance, rest, target, methods);
    append_enabled: ([], target, methods) => list::item(Abi::Enabled(target, methods));
}

#[k::function(total)]
fn UpdateEnabledEntry(
    first: k::Term<ExecutionAbi>,
    instance: k::Term<ExecutionInstance>,
    rest: k::Term<List<ExecutionAbi>>,
    target: k::Term<ExecutionInstance>,
    methods: k::Term<List<List<Int>>>,
) -> k::Term<List<ExecutionAbi>> {
    if kequal::eq(instance, target) {
        list::concat(list::item(Abi::Enabled(target, methods)), rest)
    } else {
        list::concat(list::item(first), SetEnabled(rest, target, methods))
    }
}

#[k::function(total)]
fn ResolveHandle(
    resolver: k::Term<List<ExecutionBinding>>,
    holder: k::Term<ExecutionInstance>,
    handle: k::Term<Int>,
) -> k::Term<ExecutionResolution>;

k::equations! {
    for ResolveHandle;

    binding: ([Binding::Bound(owner, key, target), rest @ ..], holder, handle) =>
        MatchBinding(owner, key, target, rest, holder, handle);

    unbound: ([], _, _) => Resolution::Unbound();
}

#[k::function(total)]
fn MatchAbi(
    instance: k::Term<ExecutionInstance>,
    target: k::Term<ExecutionInstance>,
    methods: k::Term<List<List<Int>>>,
    rest: k::Term<List<ExecutionAbi>>,
) -> k::Term<List<List<Int>>> {
    if kequal::eq(instance, target) {
        methods
    } else {
        EnabledMethods(rest, target)
    }
}

#[k::function(total)]
fn MatchBinding(
    owner: k::Term<ExecutionInstance>,
    key: k::Term<Int>,
    target: k::Term<ExecutionInstance>,
    rest: k::Term<List<ExecutionBinding>>,
    holder: k::Term<ExecutionInstance>,
    handle: k::Term<Int>,
) -> k::Term<ExecutionResolution> {
    if kequal::eq(owner, holder) && key == handle {
        Resolution::Found(target)
    } else {
        ResolveHandle(rest, holder, handle)
    }
}

#[k::function(total)]
fn ReceivesCallResult(current: k::Term<ExecutionInstance>) -> k::Term<Bool>;

k::equations! {
    for ReceivesCallResult;
    token_cannot_receive_call_result: (Instance::Token(_)) => false;
    #[k::equation(owise)]
    invocation_can_receive_call_result: (_) => true;
}

#[k::function(total)]
fn AllocateCoordinator(
    checkpoint: k::Term<ExecutionCheckpoint>,
    next_coordinator_id: k::Term<Int>,
    script: k::Term<List<Int>>,
    arguments: k::Term<List<Int>>,
    pending_resources: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for AllocateCoordinator;
    fresh_coordinator: (Checkpoint::State(_, invocation, current, head, depth, instances, frames,
        resolver, enabled, live), next_coordinator_id, script, arguments, pending_resources) =>
        Outcome::Allocated(Checkpoint::State(Phase::Running(), Invocation::CallEnterPending(),
            Instance::Coord(next_coordinator_id), head, 0,
            list::concat(instances, list::item(Instance::Coord(next_coordinator_id))),
            list::concat(frames, list::item(Frame::Call(Kind::ProgramCall(), current, arguments,
                [0, 0, 0, 0], list::item(script), invocation, head, depth))),
            resolver, enabled, live), next_coordinator_id + 1, pending_resources);
}

#[k::function(total)]
fn EntryMatches(
    entry: k::Term<ExecutionEntry>,
    resource_ids: k::Term<List<Int>>,
    script: k::Term<List<Int>>,
    arguments: k::Term<List<Int>>,
    loaded_tokens: k::Term<Int>,
    declared_tokens: k::Term<Int>,
) -> k::Term<Bool>;

k::equations! {
    for EntryMatches;
    statement_free: (Entry::Absent(), _, _, _, _, _) => true;
    statement_entry: (Entry::Declared(expected_ids, expected_script, expected_arguments), resource_ids, script, arguments, loaded, declared) =>
        loaded == declared
            && kequal::eq(expected_ids, resource_ids)
            && kequal::eq(expected_script, script)
            && kequal::eq(expected_arguments, arguments);
}

#[k::function(total)]
fn CheckHasMethod(
    state: k::Term<ExecutionCheckpoint>,
    target: k::Term<ExecutionResolution>,
    enabled: k::Term<List<ExecutionAbi>>,
    method: k::Term<List<Int>>,
    present: k::Term<Bool>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for CheckHasMethod;
    #[k::requires(kequal::eq(list::contains(method, EnabledMethods(enabled, Instance::Utxo(slot))), present))]
    has_method_utxo: (state, Resolution::Found(Instance::Utxo(slot)), enabled, method, present) =>
        Outcome::Advanced(state);
    #[k::equation(owise)]
    has_method_disabled: (_, _, _, _, _) => Outcome::Disabled();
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

#[k::function(total)]
fn ValidResources(resources: k::Term<ExecutionResources>) -> k::Term<Bool>;

k::equations! {
    for ValidResources;
    valid_resource_args: (Resources::Args(kinds, handles)) =>
        kinds >= 0 && kinds < 256 && list::size(handles) == 4 && CheckResourceLanes(kinds, handles, false);
}

#[k::function(total)]
fn CheckResourceLanes(
    kinds: k::Term<Int>,
    handles: k::Term<List<Int>>,
    seen_zero: k::Term<Bool>,
) -> k::Term<Bool>;

k::equations! {
    for CheckResourceLanes;
    resource_lanes_done: (_, [], _) => true;
    resource_lanes_step: (kinds, [handle, rest @ ..], seen_zero) =>
        CheckResourceLane(kinds % 4, handle, kinds / 4, rest, seen_zero);
}

#[k::function(total)]
fn CheckResourceLane(
    kind: k::Term<Int>,
    handle: k::Term<Int>,
    next_kinds: k::Term<Int>,
    rest: k::Term<List<Int>>,
    seen_zero: k::Term<Bool>,
) -> k::Term<Bool> {
    if kind == 0 {
        handle == 0 && CheckResourceLanes(next_kinds, rest, true)
    } else if (kind == 1 || kind == 2) && !seen_zero && handle >= 0 && handle <= 4_294_967_295 {
        CheckResourceLanes(next_kinds, rest, false)
    } else {
        false
    }
}

#[k::function(total)]
fn ResolveCallResources(
    state: k::Term<ExecutionCheckpoint>,
    caller: k::Term<ExecutionInstance>,
    resolver: k::Term<List<ExecutionBinding>>,
    resources: k::Term<ExecutionResources>,
    next_coordinator_id: k::Term<Int>,
    script: k::Term<List<Int>>,
    arguments: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for ResolveCallResources;
    resolve_call_args: (state, caller, resolver, Resources::Args(kinds, handles), next_coordinator_id, script, arguments) =>
        ResolveCallLanes(state, caller, resolver, kinds, handles, [], next_coordinator_id, script, arguments);
}

#[k::function(total)]
fn ResolveCallLanes(
    state: k::Term<ExecutionCheckpoint>,
    caller: k::Term<ExecutionInstance>,
    resolver: k::Term<List<ExecutionBinding>>,
    kinds: k::Term<Int>,
    handles: k::Term<List<Int>>,
    pending: k::Term<List<Int>>,
    next_coordinator_id: k::Term<Int>,
    script: k::Term<List<Int>>,
    arguments: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for ResolveCallLanes;
    call_lanes_resolved: (state, _, _, _, [], pending, next_coordinator_id, script, arguments) =>
        AllocateCoordinator(state, next_coordinator_id, script, arguments, pending);
    call_lanes_step: (state, caller, resolver, kinds, [handle, rest @ ..], pending, next_coordinator_id, script, arguments) =>
        ResolveCallLane(state, caller, resolver, kinds % 4, ResolveHandle(resolver, caller, handle), kinds / 4, rest, pending, next_coordinator_id, script, arguments);
}

#[k::function(total)]
fn ResolveCallLane(
    state: k::Term<ExecutionCheckpoint>,
    caller: k::Term<ExecutionInstance>,
    resolver: k::Term<List<ExecutionBinding>>,
    kind: k::Term<Int>,
    resolved: k::Term<ExecutionResolution>,
    next_kinds: k::Term<Int>,
    rest: k::Term<List<Int>>,
    pending: k::Term<List<Int>>,
    next_coordinator_id: k::Term<Int>,
    script: k::Term<List<Int>>,
    arguments: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for ResolveCallLane;
    call_lane_empty: (state, caller, resolver, 0, _, next_kinds, rest, pending, next_coordinator_id, script, arguments) =>
        ResolveCallLanes(state, caller, resolver, next_kinds, rest, list::concat(pending, [0]), next_coordinator_id, script, arguments);
    call_lane_utxo: (state, caller, resolver, 1, Resolution::Found(Instance::Utxo(slot)), next_kinds, rest, pending, next_coordinator_id, script, arguments) =>
        ResolveCallLanes(state, caller, resolver, next_kinds, rest, list::concat(pending, [slot * 4 + 1]), next_coordinator_id, script, arguments);
    call_lane_token: (state, caller, resolver, 2, Resolution::Found(Instance::Token(slot)), next_kinds, rest, pending, next_coordinator_id, script, arguments) =>
        ResolveCallLanes(state, caller, resolver, next_kinds, rest, list::concat(pending, [slot * 4 + 2]), next_coordinator_id, script, arguments);
    #[k::equation(owise)]
    call_lane_invalid: (_, _, _, _, _, _, _, _, _, _, _) => Outcome::Disabled();
}

#[k::function(total)]
fn EnterWithResources(
    state: k::Term<ExecutionCheckpoint>,
    resources: k::Term<ExecutionResources>,
    pending: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for EnterWithResources;
    enter_resource_args: (state, Resources::Args(kinds, handles), pending) =>
        BindEnterLanes(state, kinds, handles, pending);
}

#[k::function(total)]
fn BindEnterLanes(
    state: k::Term<ExecutionCheckpoint>,
    kinds: k::Term<Int>,
    handles: k::Term<List<Int>>,
    pending: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for BindEnterLanes;
    enter_lanes_done: (state, _, [], []) => Outcome::Advanced(state);
    enter_lanes_step: (state, kinds, [handle, rest @ ..], [id, id_rest @ ..]) =>
        BindEnterLane(state, kinds % 4, handle, id, kinds / 4, rest, id_rest);
    #[k::equation(owise)]
    enter_lanes_mismatched: (_, _, _, _) => Outcome::Disabled();
}

#[k::function(total)]
fn BindEnterLane(
    state: k::Term<ExecutionCheckpoint>,
    kind: k::Term<Int>,
    handle: k::Term<Int>,
    id: k::Term<Int>,
    next_kinds: k::Term<Int>,
    rest: k::Term<List<Int>>,
    id_rest: k::Term<List<Int>>,
) -> k::Term<ExecutionOutcome>;

k::equations! {
    for BindEnterLane;
    enter_lane_empty: (state, 0, _, 0, next_kinds, rest, id_rest) =>
        BindEnterLanes(state, next_kinds, rest, id_rest);
    #[k::requires(id > 0 && id <= 4_294_967_295 && id % 4 == 1 && kequal::eq(ResolveHandle(resolver, current, handle), Resolution::Unbound()))]
    enter_lane_utxo: (Checkpoint::State(phase, invocation, current, head, depth, instances, frames, resolver, enabled, live),
        1, handle, id, next_kinds, rest, id_rest) =>
        BindEnterLanes(Checkpoint::State(phase, invocation, current, head, depth, instances, frames,
            list::concat(resolver, list::item(Binding::Bound(current, handle, Instance::Utxo(id / 4)))),
            enabled, live), next_kinds, rest, id_rest);
    #[k::requires(id > 0 && id <= 4_294_967_295 && id % 4 == 2 && kequal::eq(ResolveHandle(resolver, current, handle), Resolution::Unbound()))]
    enter_lane_token: (Checkpoint::State(phase, invocation, current, head, depth, instances, frames, resolver, enabled, live),
        2, handle, id, next_kinds, rest, id_rest) =>
        BindEnterLanes(Checkpoint::State(phase, invocation, current, head, depth, instances, frames,
            list::concat(resolver, list::item(Binding::Bound(current, handle, Instance::Token(id / 4)))),
            enabled, live), next_kinds, rest, id_rest);
    #[k::equation(owise)]
    enter_lane_invalid: (_, _, _, _, _, _, _) => Outcome::Disabled();
}
