//! Dynamically scoped effect handling within and across guest invocations.

use super::invocation::ValidInvocation;
use super::observation::Event;
use super::{Activation, Destination, Environment, Receiver, Step, place};
use crate::guest::Guest;
use crate::image::{
    Application, Arguments, Code, CompiledHandler, EvaluatedValue, HandlerCode, Instruction,
    LinkedEntry, RuntimeValue, ValueType,
};
use k::builtin::{Int, List, kequal, list, map};
use starstream_typed_ast::TypedParameter;
use starstream_typed_ast::call::DeclId;
use starstream_typed_ast::effect::{Capture, CaptureSource, EffectIdentity, EffectName};
use starstream_typed_ast::structural_type::StructuralType;

k::sorts! {
    EffectScope;
    ClosedHandler;
    EffectCall;
    HandlerSelection;
    EffectStep: k::KItem;
}

#[k::constructors(sort = EffectScope, result = k::KResult, internal)]
pub enum Scope {
    #[k::syntax("#activeEffectScope({owner}, {handlers})")]
    Active {
        owner: Receiver,
        handlers: List<ClosedHandler>,
    },
}

#[k::constructors(sort = ClosedHandler, result = k::KResult, internal)]
pub enum Closure {
    #[k::syntax("#closedEffectHandler({effect}, {parameters}, {body}, {captures})")]
    Clause {
        effect: EffectIdentity,
        parameters: List<TypedParameter>,
        body: Code,
        captures: List<RuntimeValue>,
    },
}

#[k::constructors(sort = EffectCall, result = k::KResult, internal)]
pub enum Call {
    #[k::syntax(
        "#pendingEffect({raiser}, {effect}, {arguments}, {result}, {destination}, {activation})"
    )]
    Pending {
        raiser: Receiver,
        effect: EffectIdentity,
        arguments: List<RuntimeValue>,
        result: ValueType,
        destination: Destination,
        activation: Activation,
    },
}

#[k::constructors(sort = HandlerSelection, result = k::KResult, internal)]
pub enum Selection {
    #[k::syntax("#selectedEffectHandler({handler})")]
    Found { handler: ClosedHandler },
    #[k::syntax("#noEffectHandler")]
    Absent(),
}

#[k::constructors(sort = EffectStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#installEffectScope({owner}, {subject}, {handlers}, {next}, {promotion})")]
    InstallScope {
        owner: Receiver,
        subject: Code,
        handlers: List<HandlerCode>,
        next: Code,
        promotion: place::Promotion,
    },
    #[k::syntax("#leaveTryScope({owner}, {handlers}, {next}, {owned})")]
    LeaveScope {
        owner: Receiver,
        handlers: List<HandlerCode>,
        next: Code,
        owned: List<place::OwnedPlace>,
    },
    #[k::syntax("#searchEffect({call}, {scopes})")]
    Search {
        call: EffectCall,
        scopes: List<EffectScope>,
    },
    #[k::syntax("#tryEffectHandler({call}, {owner}, {selected}, {visible})")]
    Attempt {
        call: EffectCall,
        owner: Receiver,
        selected: HandlerSelection,
        visible: List<EffectScope>,
    },
    #[k::syntax("#resumeAfterEffect({call}, {owner}, {saved})")]
    ResumeCall {
        call: EffectCall,
        owner: Receiver,
        saved: List<EffectScope>,
    },
}

#[k::function(partial, internal)]
pub fn FindHandler(
    handlers: k::Term<List<ClosedHandler>>,
    effect: k::Term<EffectIdentity>,
    index: k::Term<Int>,
) -> k::Term<HandlerSelection>;

#[k::function(partial, internal)]
pub fn CheckHandler(
    handler: k::Term<ClosedHandler>,
    handlers: k::Term<List<ClosedHandler>>,
    effect: k::Term<EffectIdentity>,
    index: k::Term<Int>,
) -> k::Term<HandlerSelection>;

#[k::function(partial, internal)]
pub fn RegisteredEffects(
    handlers: k::Term<List<HandlerCode>>,
    index: k::Term<Int>,
) -> k::Term<List<EffectIdentity>>;

#[k::function(total, internal)]
pub fn HandlerIdentity(handler: k::Term<HandlerCode>) -> k::Term<EffectIdentity>;

k::equations! {
    for FindHandler;
    #[k::requires(index < list::size(handlers))]
    examine_clause: (handlers, effect, index) => CheckHandler(list::get(handlers, index), handlers, effect, index);
    #[k::requires(index == list::size(handlers))]
    no_clause_matches: (handlers, _, index) => Selection::Absent();
}

#[k::function(total, internal)]
pub fn EffectMatchKey(effect: k::Term<EffectIdentity>) -> k::Term<EffectIdentity>;

k::equations! {
    for EffectMatchKey;
    abi_structural_key: (EffectName::Abi(_, abi, name)) =>
        EffectName::Abi(DeclId::AbiEffect("", abi, name), abi, name);
    #[k::equation(owise)]
    exact_effect_key: (effect) => effect;
}

k::equations! {
    for CheckHandler;
    #[k::requires(kequal::eq(EffectMatchKey(candidate), EffectMatchKey(effect)))]
    matching_clause: (clause @ Closure::Clause(candidate, _, _, _), _, effect, _) =>
        Selection::Found(clause);
    #[k::requires(!kequal::eq(EffectMatchKey(candidate), EffectMatchKey(effect)))]
    different_clause: (Closure::Clause(candidate, _, _, _), handlers, effect, index) =>
        FindHandler(handlers, effect, index + 1);
}

k::equations! {
    for RegisteredEffects;
    #[k::requires(index < list::size(handlers))]
    next_effect: (handlers, index) =>
        list::concat(list::item(HandlerIdentity(list::get(handlers, index))), RegisteredEffects(handlers, index + 1));
    #[k::requires(index == list::size(handlers))]
    no_more_effects: (handlers, index) => list::empty();
}

k::equations! {
    for HandlerIdentity;
    effect_of_clause: (CompiledHandler::Clause(effect, _, _, _)) => effect;
    effect_of_capturing_clause: (CompiledHandler::CapturingClause(effect, _, _, _, _)) => effect;
}

#[k::function(partial)]
fn CloseHandlers(
    handlers: k::Term<List<HandlerCode>>,
    activation: k::Term<Activation>,
    index: k::Term<Int>,
) -> k::Term<List<ClosedHandler>>;

#[k::function(partial)]
fn CloseHandler(
    handler: k::Term<HandlerCode>,
    activation: k::Term<Activation>,
) -> k::Term<ClosedHandler>;

#[k::function(partial)]
fn CapturedArguments(
    sources: k::Term<List<CaptureSource>>,
    activation: k::Term<Activation>,
    index: k::Term<Int>,
) -> k::Term<List<RuntimeValue>>;

#[k::function(partial)]
fn ReadCapture(
    source: k::Term<CaptureSource>,
    activation: k::Term<Activation>,
) -> k::Term<RuntimeValue>;

k::equations! {
    for CloseHandlers;
    #[k::requires(index < list::size(handlers))]
    close_clause: (handlers, activation, index) =>
        list::concat(list::item(CloseHandler(list::get(handlers, index), activation)), CloseHandlers(handlers, activation, index + 1));
    #[k::requires(index == list::size(handlers))]
    clauses_closed: (handlers, _, index) => [];
}

k::equations! {
    for CloseHandler;
    plain_clause: (CompiledHandler::Clause(effect, parameters, _, body), _) => Closure::Clause(effect, parameters, body, []);
    capture_lexical_activation: (CompiledHandler::CapturingClause(effect, parameters, _, captures, body), activation) =>
        Closure::Clause(effect, parameters, body, CapturedArguments(captures, activation, 0));
}

k::equations! {
    for CapturedArguments;
    #[k::requires(index < list::size(sources))]
    next_capture: (sources, activation, index) =>
        list::concat(list::item(ReadCapture(list::get(sources, index), activation)), CapturedArguments(sources, activation, index + 1));
    #[k::requires(index == list::size(sources))]
    all_values_captured: (sources, _, index) => [];
}

k::equations! {
    for ReadCapture;
    argument_value: (Capture::Argument(slot, _), Environment::Activation(arguments, _)) => list::get(arguments, slot);
    forwarded_capture: (Capture::Inherited(slot, _), Environment::Activation(arguments, _)) => list::get(arguments, slot);
    local_value: (Capture::Local(slot, _), Environment::Activation(_, locals)) => map::get(locals, slot);
    local_place: (Capture::LocalPlace(slot, _), Environment::Activation(_, locals)) => map::get(locals, slot);
    inherited_place: (Capture::InheritedPlace(slot, _), Environment::Activation(arguments, _)) => list::get(arguments, slot);
}

k::rules! {
    for Guest;
    use Environment::Activation;
    use Step::{Apply, Evaluate, Execute, Returned, SignalTrap, Trapped};

    open_effect_scope: {
        k: [Execute(owner, Instruction::Try(subject, handlers, next), activation), ..],
        live_places, next_place,
    } => {
        k: [Control::InstallScope(owner, subject, handlers, next, place::PromoteHandlers(handlers, 0,
            place::Promoted::Scope(activation, live_places, next_place, []))), ..],
    };
    install_effect_scope: {
        k: [Control::InstallScope(owner, subject, handlers, next,
            place::Promoted::Scope(activation, places, following, owned)), ..],
        effect_scopes, instance_events, live_places: _, next_place: _,
    } => {
        k: [Execute(owner, subject, activation), Control::LeaveScope(owner, handlers, next, owned), ..],
        effect_scopes: list::concat(list::item(Scope::Active(owner, CloseHandlers(handlers, activation, 0))), effect_scopes),
        instance_events: list::concat(instance_events, list::item(Event::OpenEffectScope(owner, RegisteredEffects(handlers, 0)))),
        live_places: places, next_place: following,
    };
    // Only the resource's lexical frames follow the saved continuation.
    // Reopening Try on resume installs them above the new caller's scopes.
    suspend_through_try: {
        k: [Execute(super::Target::Utxo(id), Instruction::Suspend(point, methods, suffix), activation),
            Control::LeaveScope(super::Target::Utxo(id), handlers, next, owned), ..],
        effect_scopes: [Scope::Active(super::Target::Utxo(id), _), parents @ ..], instance_events, live_places,
    } => {
        k: [Execute(super::Target::Utxo(id), Instruction::Suspend(point, methods, Instruction::Try(suffix, handlers, next)),
            place::RestoreLocals(activation, owned, live_places)), ..],
        effect_scopes: parents,
        live_places: place::ReleasePlaces(owned, live_places),
        instance_events: list::concat(instance_events, list::item(Event::CloseEffectScope(super::Target::Utxo(id)))),
    };
    retire_through_try: {
        k: [Step::RetiringConstructor(id), Control::LeaveScope(super::Target::Utxo(id), _, _, owned), ..],
        effect_scopes: [Scope::Active(super::Target::Utxo(id), _), parents @ ..], instance_events, live_places,
    } => {
        k: [Step::RetiringConstructor(id), ..],
        effect_scopes: parents,
        live_places: place::ReleasePlaces(owned, live_places),
        instance_events: list::concat(instance_events, list::item(Event::CloseEffectScope(super::Target::Utxo(id)))),
    };
    finish_try_subject: {
        k: [Execute(owner, Instruction::FinishTry(), activation), Control::LeaveScope(owner, _, next, owned), ..],
        effect_scopes: [Scope::Active(owner, _), parents @ ..], instance_events, live_places,
    } => {
        k: [Execute(owner, next, place::RestoreLocals(activation, owned, live_places)), ..], effect_scopes: parents,
        live_places: place::ReleasePlaces(owned, live_places),
        instance_events: list::concat(instance_events, list::item(Event::CloseEffectScope(owner))),
    };
    return_through_try: {
        k: [Returned(owner, ty, value), Control::LeaveScope(owner, _, _, owned), ..],
        effect_scopes: [Scope::Active(owner, _), parents @ ..], instance_events, live_places,
    } => {
        k: [Returned(owner, ty, value), ..], effect_scopes: parents,
        live_places: place::ReleasePlaces(owned, live_places),
        instance_events: list::concat(instance_events, list::item(Event::CloseEffectScope(owner))),
    };
    trap_through_try: {
        k: [Trapped(), Control::LeaveScope(owner, _, _, owned), ..],
        effect_scopes: [Scope::Active(owner, _), parents @ ..], live_places,
    } => { k: [Trapped(), ..], effect_scopes: parents, live_places: place::ReleasePlaces(owned, live_places) };

    raise_effect: {
        k: [Apply(raiser, Application::Raise(effect, result), Arguments::End(), args, destination, activation), ..],
        effect_scopes, instance_events,
    } => {
        k: [Control::Search(Call::Pending(raiser, effect, args, result, destination, activation), effect_scopes), ..],
        instance_events: list::concat(instance_events, list::item(Event::RaiseEffect(raiser, effect, args))),
    };
    search_current_scope: {
        k: [Control::Search(Call::Pending(raiser, effect, args, result, destination, activation),
            [Scope::Active(owner, handlers), parents @ ..]), ..],
    } => {
        k: [Control::Attempt(Call::Pending(raiser, effect, args, result, destination, activation), owner,
            FindHandler(handlers, effect, 0), parents), ..],
    };
    keep_searching: {
        k: [Control::Attempt(call, _, Selection::Absent(), parents), ..],
    } => { k: [Control::Search(call, parents), ..] };
    effect_is_unhandled: {
        k: [Control::Search(Call::Pending(raiser, _, _, _, _, _), []), ..],
    } => { k: [SignalTrap(raiser, "unhandled-effect"), ..] };

    // The selected scope and every inner scope are invisible to the handler.
    #[k::requires(ValidInvocation(LinkedEntry::Code(parameters, body), args, instances, tokens))]
    call_effect_handler: {
        k: [Control::Attempt(Call::Pending(raiser, effect, args, result, destination, activation), owner,
            Selection::Found(Closure::Clause(_, parameters, body, captures)), parents), ..],
        effect_scopes: saved, instances, tokens, instance_events,
    } => {
        k: [Execute(owner, body, Activation(list::concat(args, captures), map::empty())),
            Control::ResumeCall(Call::Pending(raiser, effect, args, result, destination, activation), owner, saved), ..],
        effect_scopes: parents,
        instance_events: list::concat(instance_events, list::item(Event::EnterEffect(owner, effect, args))),
    };
    #[k::requires(!ValidInvocation(LinkedEntry::Code(parameters, body), args, instances, tokens))]
    invalid_effect_arguments: {
        k: [Control::Attempt(Call::Pending(raiser, _, args, _, _, _), _,
            Selection::Found(Closure::Clause(_, parameters, body, _)), _), ..], instances, tokens,
    } => { k: [SignalTrap(raiser, "effect-signature-mismatch"), ..] };

    #[k::requires(kequal::eq(StructuralType(expected), StructuralType(ty)))]
    resume_effect_raiser: {
        k: [Returned(owner, ty, value),
            Control::ResumeCall(Call::Pending(raiser, effect, _, expected, destination, activation), owner, saved), ..],
        effect_scopes: _, instance_events,
    } => {
        k: [Evaluate(raiser, EvaluatedValue::Value(value), destination, activation), ..],
        effect_scopes: saved,
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::ReturnEffect(owner, effect, ty, value)),
            list::item(Event::ResumeEffect(raiser, effect, ty, value)))),
    };
    #[k::requires(!kequal::eq(StructuralType(expected), StructuralType(ty)))]
    invalid_effect_result: {
        k: [Returned(owner, ty, _),
            Control::ResumeCall(Call::Pending(raiser, _, _, expected, _, _), owner, saved), ..],
        effect_scopes: _,
    } => { k: [SignalTrap(raiser, "effect-signature-mismatch"), ..], effect_scopes: saved };
    trap_during_handler: {
        k: [Trapped(), Control::ResumeCall(_, _, saved), ..], effect_scopes: _,
    } => { k: [Trapped(), ..], effect_scopes: saved };
}
