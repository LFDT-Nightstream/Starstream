//! Replay one effect protocol action from an execution checkpoint.

use crate::{Phase, TransactionPhase, ValidStorage};
use k::builtin::{Bool, Int, KSequence, List, Set, String, kequal, list, set};

k::sorts! {
    EffectActor;
    EffectPhase;
    EffectHead;
    EffectIdentity;
    EffectScopeFrame;
    EffectCallFrame;
    EffectStatus;
    EffectCheckpoint;
    EffectAction;
    EffectTraceStep: k::KItem;
    EffectTraceResult;
}

#[k::constructors(sort = EffectActor, result = k::KResult, internal)]
pub enum Actor {
    #[k::syntax("#effectCoord({id})")]
    Coord { id: Int },
    #[k::syntax("#effectUtxo({id})")]
    Utxo { id: Int },
    #[k::syntax("#effectToken({id})")]
    Token { id: Int },
}

#[k::constructors(sort = EffectPhase, result = k::KResult, internal)]
pub enum Execution {
    #[k::syntax("#effectCtorEnterPending")]
    CtorEnterPending(),
    #[k::syntax("#effectCallEnterPending")]
    CallEnterPending(),
    #[k::syntax("#effectExecuting")]
    Executing(),
    #[k::syntax("#effectConstructorExecuting")]
    ConstructorExecuting(),
    #[k::syntax("#effectRegistering")]
    Registering(),
    #[k::syntax("#effectHandlerPending")]
    EffectHandlerPending(),
    #[k::syntax("#effectHandlerExecuting")]
    EffectHandlerExecuting(),
    #[k::syntax("#effectResumePending")]
    EffectResumePending(),
    #[k::syntax("#effectCallResultPending")]
    CallResultPending(),
    #[k::syntax("#effectNewResourceHandlePending")]
    NewResourceHandlePending(),
}

#[k::constructors(sort = EffectHead, result = k::KResult, internal)]
pub enum Head {
    #[k::syntax("#noEffectHead")]
    None(),
    #[k::syntax("#effectHead({index})")]
    Some { index: Int },
}

#[k::constructors(sort = EffectScopeFrame, result = k::KResult, internal)]
pub enum Scope {
    #[k::syntax("#effectScope({parent}, {owner}, {frame_id}, {effects})")]
    Frame {
        parent: EffectHead,
        owner: EffectActor,
        frame_id: Int,
        effects: Set<EffectIdentity>,
    },
}

#[k::constructors(sort = EffectIdentity, result = k::KResult, internal)]
pub enum Identity {
    #[k::syntax("#effectIdentity({digest})")]
    Digest { digest: String },
}

#[k::constructors(sort = EffectCallFrame, result = k::KResult, internal)]
pub enum Call {
    #[k::syntax("#effectProgramCall")]
    ProgramCall(),
    #[k::syntax("#effectConstructorCall")]
    ConstructorCall(),
    #[k::syntax(
        "#effectCall({caller}, {effect}, {arguments}, {result}, {saved_phase}, {saved_head}, {saved_depth})"
    )]
    EffectCall {
        caller: EffectActor,
        effect: EffectIdentity,
        arguments: List<Int>,
        result: List<Int>,
        saved_phase: EffectPhase,
        saved_head: EffectHead,
        saved_depth: Int,
    },
}

#[k::constructors(sort = EffectStatus, result = k::KResult, internal)]
pub enum Status {
    #[k::syntax("#effectStatus({actor}, {phase}, {head}, {local_depth})")]
    Active {
        actor: EffectActor,
        phase: EffectPhase,
        head: EffectHead,
        local_depth: Int,
    },
}

#[k::constructors(sort = EffectCheckpoint, result = k::KResult, internal)]
pub enum Checkpoint {
    #[k::syntax("#effectCheckpoint({phase}, {status}, {arena}, {calls})")]
    Before {
        phase: TransactionPhase,
        status: EffectStatus,
        arena: List<EffectScopeFrame>,
        calls: List<EffectCallFrame>,
    },
}

#[k::constructors(sort = EffectAction, result = k::KResult, internal)]
pub enum Action {
    #[k::syntax("#effectPush({frame_id})")]
    Push { frame_id: Int },
    #[k::syntax("#effectAdd({effect})")]
    Add { effect: EffectIdentity },
    #[k::syntax("#effectPop")]
    Pop(),
    #[k::syntax("#effectRaise({effect}, {arguments})")]
    Raise {
        effect: EffectIdentity,
        arguments: List<Int>,
    },
    #[k::syntax("#effectSkip")]
    Skip(),
    #[k::syntax("#effectEnter({frame_id}, {effect}, {arguments})")]
    Enter {
        frame_id: Int,
        effect: EffectIdentity,
        arguments: List<Int>,
    },
    #[k::syntax("#effectExit({result})")]
    Exit { result: List<Int> },
    #[k::syntax("#effectResume({result})")]
    Resume { result: List<Int> },
}

#[k::constructors(sort = EffectTraceStep, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#effectTraceStep({checkpoint}, {action})")]
    At {
        checkpoint: EffectCheckpoint,
        action: EffectAction,
    },
}

#[k::constructors(sort = EffectTraceResult, result = k::KResult, internal)]
pub enum Outcome {
    #[k::syntax("#effectPending")]
    Pending(),
    #[k::syntax("#effectAdvanced({checkpoint})")]
    Advanced { checkpoint: EffectCheckpoint },
    #[k::syntax("#effectDisabled")]
    Disabled(),
}

#[k::configuration]
pub struct EffectTrace {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: EffectTraceResult,
}

impl EffectTrace {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] step: EffectTraceStep) -> Self {
        Self {
            k: k::k![step],
            result: Outcome::Pending(),
        }
    }
}

k::rules! {
    for EffectTrace;
    replay: { k: [Step::At(checkpoint, action)], result: Outcome::Pending() }
        => { k: [], result: Replay(checkpoint, action) };
}

#[k::end(finished)]
pub fn effect_advanced(
    k::cells! { result: k::configuration::Cell(Outcome::Advanced(_)), .. }: EffectTrace,
) {
}
#[k::end(finished)]
pub fn effect_disabled(
    k::cells! { result: k::configuration::Cell(Outcome::Disabled()), .. }: EffectTrace,
) {
}

#[k::function(partial)]
fn Replay(
    checkpoint: k::Term<EffectCheckpoint>,
    action: k::Term<EffectAction>,
) -> k::Term<EffectTraceResult>;

#[k::function(total)]
fn IsGuest(phase: k::Term<EffectPhase>) -> k::Term<Bool>;

#[k::function(total)]
fn HasEffectOwner(actor: k::Term<EffectActor>) -> k::Term<Bool>;

#[k::function(total)]
fn NeedsScope(action: k::Term<EffectAction>) -> k::Term<Bool>;

#[k::function(partial)]
fn ApplyAction(
    action: k::Term<EffectAction>,
    status: k::Term<EffectStatus>,
    arena: k::Term<List<EffectScopeFrame>>,
    calls: k::Term<List<EffectCallFrame>>,
) -> k::Term<EffectTraceResult>;

#[k::function(partial)]
fn ApplyWithScope(
    action: k::Term<EffectAction>,
    status: k::Term<EffectStatus>,
    scope: k::Term<EffectScopeFrame>,
    arena: k::Term<List<EffectScopeFrame>>,
    calls: k::Term<List<EffectCallFrame>>,
) -> k::Term<EffectTraceResult>;

#[k::function(total)]
fn Updated(
    status: k::Term<EffectStatus>,
    arena: k::Term<List<EffectScopeFrame>>,
    calls: k::Term<List<EffectCallFrame>>,
) -> k::Term<EffectTraceResult>;

k::equations! {
    for IsGuest;
    executing: (Execution::Executing()) => true;
    constructor: (Execution::ConstructorExecuting()) => true;
    registering: (Execution::Registering()) => true;
    handler: (Execution::EffectHandlerExecuting()) => true;
    #[k::equation(owise)]
    pending: (_) => false;
}

k::equations! {
    for HasEffectOwner;
    coordinator: (Actor::Coord(_)) => true;
    utxo: (Actor::Utxo(_)) => true;
    token: (Actor::Token(_)) => false;
}

k::equations! {
    for NeedsScope;
    add_needs_scope: (Action::Add(_)) => true;
    pop_needs_scope: (Action::Pop()) => true;
    skip_needs_scope: (Action::Skip()) => true;
    enter_needs_scope: (Action::Enter(_, _, _)) => true;
    #[k::equation(owise)]
    independent: (_) => false;
}

k::equations! {
    for Replay;
    #[k::requires(list::size(calls) > 0 && HasEffectOwner(actor))]
    running: (Checkpoint::Before(Phase::Running(), Status::Active(actor, phase, head, depth), arena, calls), action) =>
        ApplyAction(action, Status::Active(actor, phase, head, depth), arena, calls);
    #[k::equation(owise)]
    inactive: (_, _) => Outcome::Disabled();
}

k::equations! {
    for Updated;
    checkpoint: (status, arena, calls) => Outcome::Advanced(Checkpoint::Before(Phase::Running(), status, arena, calls));
}

k::equations! {
    for ApplyAction;

    #[k::requires(IsGuest(phase) && frame_id >= 0 && frame_id < 4_294_967_296)]
    push: (Action::Push(frame_id), Status::Active(actor, phase, head, depth), arena, calls) =>
        Updated(Status::Active(actor, phase, Head::Some(list::size(arena)), depth + 1),
            list::concat(arena, list::item(Scope::Frame(head, actor, frame_id, set::empty()))), calls);

    #[k::requires((kequal::eq(phase, Execution::Executing()) || kequal::eq(phase, Execution::ConstructorExecuting()) ||
        kequal::eq(phase, Execution::EffectHandlerExecuting())) && ValidStorage(arguments))]
    raise: (Action::Raise(effect, arguments), Status::Active(actor, phase, head, depth), arena, calls) =>
        Updated(Status::Active(actor, Execution::EffectHandlerPending(), head, depth), arena,
            list::concat(list::item(Call::EffectCall(actor, effect, arguments, [0, 0, 0, 0], phase, head, depth)), calls));

    #[k::requires(depth == 0 && ValidStorage(result))]
    accept: (Action::Exit(result), Status::Active(_, Execution::EffectHandlerExecuting(), _, depth),
        arena, [Call::EffectCall(caller, effect, arguments, _, saved_phase, saved_head, saved_depth), calls @ ..]) =>
        Updated(Status::Active(caller, Execution::EffectResumePending(), saved_head, saved_depth), arena,
            list::concat(list::item(Call::EffectCall(caller, effect, arguments, result, saved_phase, saved_head, saved_depth)), calls));

    #[k::requires(ValidStorage(result) && kequal::eq(result, expected))]
    resume: (Action::Resume(result), Status::Active(_, Execution::EffectResumePending(), head, depth),
        arena, [Call::EffectCall(caller, _, _, expected, saved_phase, _, _), calls @ ..]) =>
        Updated(Status::Active(caller, saved_phase, head, depth), arena, calls);

    #[k::requires(NeedsScope(action) && index >= 0 && index < list::size(arena))]
    with_scope: (action, Status::Active(actor, phase, Head::Some(index), depth), arena, calls) =>
        ApplyWithScope(action, Status::Active(actor, phase, Head::Some(index), depth), list::get(arena, index), arena, calls);

    #[k::equation(owise)]
    action_disabled: (_, _, _, _) => Outcome::Disabled();
}

k::equations! {
    for ApplyWithScope;

    #[k::requires(IsGuest(phase) && depth > 0)]
    add: (Action::Add(effect), Status::Active(actor, phase, Head::Some(index), depth), Scope::Frame(parent, owner, id, effects), arena, calls) =>
        Updated(Status::Active(actor, phase, Head::Some(index), depth),
            list::update(arena, index, Scope::Frame(parent, owner, id, set::union(effects, set::item(effect)))), calls);

    #[k::requires(IsGuest(phase) && depth > 0)]
    pop: (Action::Pop(), Status::Active(actor, phase, _, depth), Scope::Frame(parent, _, _, _), arena, calls) =>
        Updated(Status::Active(actor, phase, parent, depth - 1), arena, calls);

    #[k::requires(!set::contains(effect, effects))]
    skip: (Action::Skip(), Status::Active(actor, Execution::EffectHandlerPending(), _, depth),
        Scope::Frame(parent, _, _, effects), arena,
        [Call::EffectCall(caller, effect, arguments, result, saved_phase, saved_head, saved_depth), calls @ ..]) =>
        Updated(Status::Active(actor, Execution::EffectHandlerPending(), parent, depth), arena,
            list::concat(list::item(Call::EffectCall(caller, effect, arguments, result, saved_phase, saved_head, saved_depth)), calls));

    #[k::requires(frame_id == expected_id && ValidStorage(arguments) && kequal::eq(effect, expected_effect) &&
        kequal::eq(arguments, expected_arguments) && set::contains(effect, effects))]
    enter: (Action::Enter(frame_id, effect, arguments), Status::Active(_, Execution::EffectHandlerPending(), _, _),
        Scope::Frame(parent, owner, expected_id, effects), arena,
        [Call::EffectCall(caller, expected_effect, expected_arguments, result, saved_phase, saved_head, saved_depth), calls @ ..]) =>
        Updated(Status::Active(owner, Execution::EffectHandlerExecuting(), parent, 0), arena,
            list::concat(list::item(Call::EffectCall(caller, expected_effect, expected_arguments, result, saved_phase, saved_head, saved_depth)), calls));

    #[k::equation(owise)]
    scope_action_disabled: (_, _, _, _, _) => Outcome::Disabled();
}
