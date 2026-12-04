//! Check ABI effect declarations, calls, and handler scopes.

use crate::aggregate::ImportTypeScope;
use crate::annotations::{AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::calls::PreludeTypeBindings;
use crate::artifact::TypedBlockOf;
use crate::capture::{BodySlots, HandlerCaptures, HandlerSlots};
use crate::control::{BlockResult, Diverges};
use crate::invoke::{FindBinding, FindCallName, PlanCallArguments};
use crate::names::IdentifierText;
use crate::qualified::{QualifiedKeywordBinding, ResolveQualifiedNamespace};
use crate::parameters::{AddTypedParameter, CheckResourceParameters, CheckedParameters, ParameterCheck, ParameterTypes, TypedParameterOf};
use crate::plan::{ValueScope, Binding, BindingName, BindingPlace, Place, BodyDestination, BoundName, Child, Collect, DiscardDestination, EmptyTail, HandlerDestination, Lexical, Pending, Plan, PlanBody, WithError};
use crate::types::{ClassifyMismatch, Equate, Expected, Solution, Substitution, TypeRef};
use crate::validate::{Follow, PlanValidity, SupportsResult, Validate, Validity};
use k::builtin::{Bool, Int, List, Map, list, map, set, string};
use starstream_syntax::abi::{AbiDeclaration, AbiSignatures, Signature, SignatureList};
use starstream_syntax::effects::{EffectHandler, Handler as SourceHandler, HandlerList, HandlerScope, Handlers, TryStatement};
use starstream_syntax::pattern::{PatternArgumentList, PatternArguments};
use starstream_syntax::{Arguments, BindingPattern, Body, Scope as SourceScope, ScopedName, SourceDeclarations, SourceIdentifier, SourceProgram, TypeAnnotation, UnitSyntax};
use starstream_syntax::utxo::UtxoParameters;
use starstream_typed_ast::aggregate::Payload;
use starstream_typed_ast::effect::{CaptureSource, EffectFor, EffectIdentity, Handler, TypedHandler};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Definition, TypedBody, TypedDefinition, TypedParameter};

k::sorts! { EffectDeclaration; HandlerPlan; }

#[k::constructors(sort = EffectDeclaration, result = k::KResult, internal)]
pub enum Profile {
    #[k::syntax("#effectDeclaration({abi}, {name}, {parameters}, {result})")]
    Declared { abi: string::String, name: string::String, parameters: List<TypedParameter>, result: ValueType },
}

#[k::constructors(sort = HandlerPlan, result = k::KResult, internal)]
pub enum PlannedHandler {
    #[k::syntax("#plannedHandler({effect}, {parameters}, {result}, {body}, {site})")]
    Ready { effect: EffectIdentity, parameters: List<TypedParameter>, result: ValueType, body: Plan, site: Int },
    #[k::syntax("#invalidHandler({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedHandler")]
    Unsupported(),
}

#[k::function(partial, internal)]
pub fn EffectDeclarations(source: k::Term<SourceProgram>) -> k::Term<List<EffectDeclaration>>;

#[k::function(partial, internal)]
pub fn AbiEffectDeclarations(signatures: k::Term<AbiSignatures>, abi: k::Term<string::String>) -> k::Term<List<EffectDeclaration>>;

#[k::function(partial, internal)]
pub fn NewEffect(
    abi: k::Term<string::String>, name: k::Term<SourceIdentifier>, parameters: k::Term<CheckedParameters>, result: k::Term<AnnotationResolution>,
) -> k::Term<List<EffectDeclaration>>;

k::equations! {
    for EffectDeclarations;
    more_declarations: (SourceDeclarations::More(head, rest)) =>
        list::concat(EffectDeclarations(head), EffectDeclarations(rest));
    effect_abi: (AbiDeclaration::Declare(abi, signatures)) => AbiEffectDeclarations(signatures, IdentifierText(abi));
    #[k::equation(owise)]
    no_declarations: (_) => [];
}

k::equations! {
    for AbiEffectDeclarations;
    more_signatures: (SignatureList::More(head, rest), abi) =>
        list::concat(AbiEffectDeclarations(head, abi), AbiEffectDeclarations(rest, abi));
    unit_effect: (Signature::UnitEffect(name), abi) =>
        list::item(Profile::Declared(abi, IdentifierText(name), [], AggregateType::Unit()));
    value_effect: (Signature::ValueEffect(name, ty), abi) =>
        NewEffect(abi, name, ParameterCheck::Ready([], map::empty()), EffectResult(ty));
    parameterized_unit_effect: (Signature::UnitEffectWithParameters(name, parameters), abi) =>
        NewEffect(abi, name, EffectParameters(parameters), ResolvedAnnotation::Known(AggregateType::Unit()));
    parameterized_value_effect: (Signature::ValueEffectWithParameters(name, parameters, ty), abi) =>
        NewEffect(abi, name, EffectParameters(parameters), EffectResult(ty));
    #[k::equation(owise)]
    no_effect_declaration: (_, _) => [];
}

#[k::function(partial, internal)]
pub fn EffectParameters(parameters: k::Term<UtxoParameters>) -> k::Term<CheckedParameters> {
    CheckResourceParameters(parameters, ImportTypeScope(), ParameterCheck::Ready([], map::empty()))
}

#[k::function(partial, internal)]
pub fn EffectResult(annotation: k::Term<TypeAnnotation>) -> k::Term<AnnotationResolution> {
    ScopedAnnotation(annotation, PreludeTypeBindings())
}

#[k::function(total, internal)]
pub fn SupportsEffectResult(resolved: k::Term<AnnotationResolution>) -> k::Term<Bool>;

k::equations! {
    for SupportsEffectResult;
    known_result: (ResolvedAnnotation::Known(ty)) => SupportsResult(ty);
    #[k::equation(owise)]
    unavailable_result: (_) => false;
}

k::equations! {
    for NewEffect;
    checked_effect: (abi, name, ParameterCheck::Ready(params, _), ResolvedAnnotation::Known(result)) =>
        list::item(Profile::Declared(abi, IdentifierText(name), params, result));
    #[k::equation(owise)]
    invalid_effect: (_, _, _, _) => [];
}

#[k::function(partial, internal)]
pub fn EffectBindings(
    declarations: k::Term<List<EffectDeclaration>>, index: k::Term<Int>, bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn AddEffect(
    declaration: k::Term<EffectDeclaration>, bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for EffectBindings;
    #[k::requires(index < list::size(declarations))]
    next_binding: (declarations, index, bindings) =>
        EffectBindings(declarations, index + 1, AddEffect(list::get(declarations, index), bindings));
    #[k::requires(index == list::size(declarations))]
    done_binding: (declarations, index, bindings) => bindings;
}

k::equations! {
    for AddEffect;
    bind_declared_effect: (Profile::Declared(abi, name, params, result), bindings) =>
        map::update(bindings, name, BoundName::Bound(BindingPlace::Effect(EffectFor(abi, name),
            ParameterTypes(params, 0)), Expected::Fixed(result), false));
}

#[k::function(partial, internal)]
pub fn EffectDefinitions(declarations: k::Term<List<EffectDeclaration>>, index: k::Term<Int>) -> k::Term<List<TypedDefinition>>;

#[k::function(partial, internal)]
pub fn TypedEffect(declaration: k::Term<EffectDeclaration>) -> k::Term<TypedDefinition>;

k::equations! {
    for EffectDefinitions;
    #[k::requires(index < list::size(declarations))]
    next_definition: (declarations, index) => list::concat(list::item(TypedEffect(list::get(declarations, index))),
        EffectDefinitions(declarations, index + 1));
    #[k::requires(index == list::size(declarations))]
    done_definitions: (declarations, index) => [];
}

k::equations! {
    for TypedEffect;
    effect_artifact: (Profile::Declared(abi, name, params, result)) => Definition::Effect(EffectFor(abi, name), params, result);
}

#[k::function(partial, internal)]
pub fn FindEffect(name: k::Term<ScopedName>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<Binding>;

#[k::equation]
fn plain_effect_name(
    name: SourceIdentifier, scope: Map,
    k::term![FindEffect(name, scope)]: k::Term<Binding>,
) -> k::Term<Binding> {
    FindCallName(name, scope)
}

k::equations! {
    for FindEffect;
    qualified_effect_name: (SourceScope::Qualified(prefix, rest), scope) =>
        QualifiedKeywordBinding(ResolveQualifiedNamespace(IdentifierText(prefix), rest, scope));
}

#[k::function(partial, internal)]
pub fn PlanRaise(
    binding: k::Term<Binding>, arguments: k::Term<Arguments>, expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>, id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanRaiseWithoutArguments(binding: k::Term<Binding>, expected: k::Term<TypeRef>) -> k::Term<Plan>;

#[k::function(total, internal)]
pub fn InvalidRaise(binding: k::Term<Binding>) -> k::Term<Plan>;

k::equations! {
    for PlanRaise;
    known_effect: (BoundName::Bound(BindingPlace::Effect(effect, parameters), actual, _), arguments, expected, scope, id) =>
        Pending::Raise(effect, PlanCallArguments(arguments, parameters, scope, id), actual, expected);
    #[k::equation(owise)]
    invalid_effect_call: (binding, _, _, _, _) => InvalidRaise(binding);
}

k::equations! {
    for PlanRaiseWithoutArguments;
    #[k::requires(list::size(parameters) == 0)]
    zero_arguments: (BoundName::Bound(BindingPlace::Effect(effect, parameters), actual, _), expected) =>
        Pending::Raise(effect, [], actual, expected);
    #[k::requires(list::size(parameters) != 0)]
    missing_arguments: (BoundName::Bound(BindingPlace::Effect(_, parameters), _, _), _) => Pending::Error("call-argument-count");
    #[k::equation(owise)]
    non_effect: (binding, _) => InvalidRaise(binding);
}

k::equations! {
    for InvalidRaise;
    missing_effect: (BoundName::Missing()) => Pending::Error("unbound-name");
    missing_namespace: (BoundName::MissingNamespace()) => Pending::Error("unknown-namespace");
    ordinary_function: (BoundName::Bound(BindingPlace::Function(_, _), _, _)) => Pending::Error("raise-not-required");
    tuple_constructor_raise: (BoundName::Bound(BindingPlace::Variant(_, Payload::Tuple(_)), _, _)) => Pending::Error("raise-not-required");
    ordinary_parameterless_function: (BoundName::Bound(BindingPlace::Callable(starstream_typed_ast::call::Callee::Script(_)), _, _)) =>
        Pending::Error("raise-not-required");
    runtime_keyword: (BoundName::Bound(BindingPlace::Callable(starstream_typed_ast::call::Callee::Host(_)), _, _)) =>
        Pending::Error("wrong-call-keyword");
    event_keyword: (BoundName::Bound(BindingPlace::Event(_, _), _, _)) => Pending::Error("wrong-call-keyword");
    #[k::equation(owise)]
    not_a_callable_effect: (_) => Pending::Error("not-callable");
}

#[k::function(partial, internal)]
pub fn PlanTry(
    statement: k::Term<TryStatement>, next: k::Term<Plan>, destination: k::Term<BodyDestination>,
    scope: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn FinalTry(plan: k::Term<Plan>, destination: k::Term<BodyDestination>) -> k::Term<Plan>;

k::equations! {
    for FinalTry;
    #[k::requires(Diverges(subject))]
    no_fallthrough: (Pending::Try(subject, handlers, _), destination) =>
        Pending::Try(subject, handlers, EmptyTail(DiscardDestination(destination)));
    #[k::equation(owise)]
    ordinary_fallthrough: (plan, _) => plan;
}

#[k::function(partial, internal)]
pub fn PlanHandlers(source: k::Term<Handlers>, destination: k::Term<BodyDestination>, scope: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>) -> k::Term<List<HandlerPlan>>;

#[k::function(partial, internal)]
pub fn PlanHandler(source: k::Term<EffectHandler>, destination: k::Term<BodyDestination>, scope: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>) -> k::Term<HandlerPlan>;

#[k::function(partial, internal)]
pub fn TrySubject(
    body: k::Term<Body>, destination: k::Term<BodyDestination>, scope: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>,
) -> k::Term<Plan> {
    PlanBody(body, DiscardDestination(destination), Lexical::Scope(scope, set::empty()), id)
}

k::equations! {
    for PlanTry;
    protected_body: (HandlerScope::Try(subject, handlers), next, destination, scope, id) =>
        Pending::Try(TrySubject(subject, destination, scope, Child(id, 1)),
            PlanHandlers(handlers, destination, scope, Child(id, 2)), next);
    unhandled_body: (HandlerScope::TryWithoutHandlers(subject), next, destination, scope, id) =>
        Pending::Try(TrySubject(subject, destination, scope, Child(id, 1)), [], next);
    empty_protected_body: (HandlerScope::TryEmpty(handlers), next, destination, scope, id) =>
        PlanTry(HandlerScope::Try(UnitSyntax::Unit(), handlers), next, destination, scope, id);
    empty_unhandled_body: (HandlerScope::TryEmptyWithoutHandlers(), next, destination, scope, id) =>
        Pending::Try(EmptyTail(DiscardDestination(destination)), [], next);
}

k::equations! {
    for PlanHandlers;
    remaining_handlers: (HandlerList::More(handler, rest), function, scope, id) =>
        list::concat(list::item(PlanHandler(handler, function, scope, Child(id, 1))), PlanHandlers(rest, function, scope, Child(id, 2)));
}

#[k::equation]
fn final_handler(
    handler: EffectHandler, function: BodyDestination, scope: Map, id: Int,
    k::term![PlanHandlers(handler, function, scope, id)]: k::Term<List>,
) -> k::Term<List> {
    list::item(PlanHandler(handler, function, scope, id))
}

#[k::function(partial, internal)]
pub fn HandlerWithParameters(
    effect: k::Term<Binding>, patterns: k::Term<PatternArguments>, body: k::Term<Body>, function: k::Term<BodyDestination>,
    scope: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>,
) -> k::Term<HandlerPlan>;

#[k::function(partial, internal)]
pub fn HandlerWithoutParameters(
    effect: k::Term<Binding>, body: k::Term<Body>, function: k::Term<BodyDestination>,
    scope: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>,
) -> k::Term<HandlerPlan>;

#[k::function(total, internal)]
pub fn InvalidHandler(effect: k::Term<Binding>) -> k::Term<HandlerPlan>;

k::equations! {
    for PlanHandler;
    parameterized_handler: (SourceHandler::With(effect, parameters, body), function, scope, id) =>
        HandlerWithParameters(FindEffect(effect, scope), parameters, body, function, scope, id);
    parameterless_handler: (SourceHandler::WithNoParameters(effect, body), function, scope, id) =>
        HandlerWithoutParameters(FindEffect(effect, scope), body, function, scope, id);
    empty_parameterized_handler: (SourceHandler::WithEmpty(effect, parameters), function, scope, id) =>
        HandlerWithParameters(FindEffect(effect, scope), parameters, UnitSyntax::Unit(), function, scope, id);
    empty_parameterless_handler: (SourceHandler::WithNoParametersEmpty(effect), function, scope, id) =>
        HandlerWithoutParameters(FindEffect(effect, scope), UnitSyntax::Unit(), function, scope, id);
}

k::equations! {
    for HandlerWithParameters;
    prepare_handler: (BoundName::Bound(BindingPlace::Effect(effect, types), Expected::Fixed(result), _), patterns, body, function, scope, id) =>
        CheckedHandler(effect, result, BindHandlerParameters(patterns, types, 0, ParameterCheck::Ready([], map::empty())), body, function, scope, id);
    #[k::equation(owise)]
    invalid_handler_target: (binding, _, _, _, _, _) => InvalidHandler(binding);
}

k::equations! {
    for HandlerWithoutParameters;
    #[k::requires(list::size(types) == 0)]
    prepare_parameterless_handler: (BoundName::Bound(BindingPlace::Effect(effect, types), Expected::Fixed(result), _), body, function, scope, id) =>
        CheckedHandler(effect, result, ParameterCheck::Ready([], map::empty()), body, function, scope, id);
    #[k::requires(list::size(types) != 0)]
    missing_handler_parameters: (BoundName::Bound(BindingPlace::Effect(_, types), _, _), _, _, _, _) =>
        PlannedHandler::Rejected("call-argument-count");
    #[k::equation(owise)]
    invalid_parameterless_handler: (binding, _, _, _, _) => InvalidHandler(binding);
}

k::equations! {
    for InvalidHandler;
    unknown_handler: (BoundName::Missing()) => PlannedHandler::Rejected("unbound-name");
    unknown_handler_namespace: (BoundName::MissingNamespace()) => PlannedHandler::Rejected("unknown-namespace");
    handler_requires_effect: (BoundName::Bound(BindingPlace::Function(_, _), _, _)) => PlannedHandler::Rejected("with-requires-effect");
    tuple_constructor_handler: (BoundName::Bound(BindingPlace::Variant(_, Payload::Tuple(_)), _, _)) => PlannedHandler::Rejected("with-requires-effect");
    direct_handler_requires_effect: (BoundName::Bound(BindingPlace::Callable(_), _, _)) => PlannedHandler::Rejected("with-requires-effect");
    event_handler_requires_effect: (BoundName::Bound(BindingPlace::Event(_, _), _, _)) => PlannedHandler::Rejected("with-requires-effect");
    #[k::equation(owise)]
    handler_target_not_callable: (_) => PlannedHandler::Rejected("not-callable");
}

#[k::function(partial, internal)]
pub fn BindHandlerParameters(
    patterns: k::Term<PatternArguments>, types: k::Term<List<ValueType>>, index: k::Term<Int>, bindings: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters>;

#[k::function(partial, internal)]
pub fn BindHandlerPattern(pattern: k::Term<BindingPattern>, ty: k::Term<ValueType>, bindings: k::Term<CheckedParameters>) -> k::Term<CheckedParameters>;

k::equations! {
    for BindHandlerParameters;
    #[k::requires(index < list::size(types))]
    remaining_parameters: (PatternArgumentList::MorePatternArguments(pattern, rest), types, index, bindings) =>
        BindHandlerParameters(rest, types, index + 1, BindHandlerPattern(pattern, list::get(types, index), bindings));
    #[k::requires(index + 1 == list::size(types))]
    trailing_parameter: (PatternArgumentList::TrailingPatternArgument(pattern), types, index, bindings) =>
        BindHandlerPattern(pattern, list::get(types, index), bindings);
    #[k::equation(owise)]
    wrong_parameter_count: (_, _, _, _) => ParameterCheck::Rejected("call-argument-count");
}

#[k::equation]
#[k::requires(index + 1 == list::size(types))]
fn last_handler_parameter(
    pattern: BindingPattern, types: List, index: Int, bindings: CheckedParameters,
    k::term![BindHandlerParameters(pattern, types, index, bindings)]: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters> {
    BindHandlerPattern(pattern, list::get(types, index), bindings)
}

#[k::equation]
#[k::requires(string::ne(IdentifierText(name), "_"))]
fn named_pattern_parameter(
    name: SourceIdentifier, ty: ValueType, bindings: CheckedParameters,
    k::term![BindHandlerPattern(name, ty, bindings)]: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters> {
    AddTypedParameter(name, ty, false, bindings)
}

#[k::equation]
#[k::requires(string::eq(IdentifierText(name), "_"))]
fn ignored_pattern_parameter(
    name: SourceIdentifier, ty: ValueType, params: List, bindings: Map,
    k::term![BindHandlerPattern(name, ty, ParameterCheck::Ready(params, bindings))]: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters> {
    ParameterCheck::Ready(list::concat(params, list::item(TypedParameterOf("_", list::size(params), ty))), bindings)
}

k::equations! {
    for BindHandlerPattern;
    #[k::equation(owise)]
    unsupported_pattern: (_, _, _) => ParameterCheck::Unsupported();
}

#[k::function(partial, internal)]
pub fn CheckedHandler(
    effect: k::Term<EffectIdentity>, result: k::Term<ValueType>, params: k::Term<CheckedParameters>,
    body: k::Term<Body>, function: k::Term<BodyDestination>, scope: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>,
) -> k::Term<HandlerPlan>;

#[k::function(partial, internal)]
pub fn HandlerScopeBindings(
    keys: k::Term<List<BindingName>>, index: k::Term<Int>, scope: k::Term<Map<BindingName, Binding>>, site: k::Term<Int>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(total, internal)]
pub fn HandlerBinding(binding: k::Term<Binding>, site: k::Term<Int>) -> k::Term<Binding>;

k::equations! {
    for CheckedHandler;
    checked_handler_body: (effect, result, ParameterCheck::Ready(params, local), body, function, scope, id) =>
        PlannedHandler::Ready(effect, params, result,
            PlanBody(body, HandlerDestination(function, result),
                Lexical::Scope(map::update_all(HandlerScopeBindings(map::keys_list(scope), 0, scope, id), local), set::empty()), id), id);
    upstream_parameter_error: (_, _, ParameterCheck::Rejected(reason), _, _, _, _) => PlannedHandler::Rejected(reason);
    unsupported_parameters: (_, _, ParameterCheck::Unsupported(), _, _, _, _) => PlannedHandler::Unsupported();
}

k::equations! {
    for HandlerScopeBindings;
    #[k::requires(index < list::size(keys))]
    scope_binding: (keys, index, scope, site) => map::update(
        HandlerScopeBindings(keys, index + 1, scope, site), list::get(keys, index),
        HandlerBinding(FindBinding(scope, list::get(keys, index)), site));
    #[k::requires(index == list::size(keys))]
    complete_handler_scope: (keys, index, scope, _) => map::empty();
}

// Keep lexical capture origins so unsupported forms still receive source diagnostics.
// Immutable scalar reads reach closure publication.
// Mutable scalar locals retain their lexical place through handler publication.
k::equations! {
    for HandlerBinding;
    immutable_parameter: (BoundName::Bound(place @ BindingPlace::Argument(_), ty, false), site) =>
        BoundName::Bound(BindingPlace::CaptureAt(site, place), ty, false);
    immutable_public_parameter: (BoundName::Bound(place @ BindingPlace::PublicArgument(_), ty, false), site) =>
        BoundName::Bound(BindingPlace::CaptureAt(site, place), ty, false);
    immutable_local: (BoundName::Bound(place @ BindingPlace::Local(_), ty, false), site) =>
        BoundName::Bound(BindingPlace::CaptureAt(site, place), ty, false);
    immutable_public_local: (BoundName::Bound(place @ BindingPlace::PublicLocal(_), ty, false), site) =>
        BoundName::Bound(BindingPlace::CaptureAt(site, place), ty, false);
    forward_immutable_capture: (BoundName::Bound(place @ BindingPlace::CaptureAt(_, _), ty, false), site) =>
        BoundName::Bound(BindingPlace::CaptureAt(site, place), ty, false);
    mutable_parameter: (BoundName::Bound(place @ BindingPlace::Argument(_), ty, true), _) =>
        BoundName::Bound(CapturePlace(place), ty, true);
    mutable_public_parameter: (BoundName::Bound(place @ BindingPlace::PublicArgument(_), ty, true), _) =>
        BoundName::Bound(CapturePlace(place), ty, true);
    mutable_local: (BoundName::Bound(place @ BindingPlace::Local(_), ty, true), site) =>
        BoundName::Bound(BindingPlace::MutableAt(site, place), ty, true);
    mutable_public_local: (BoundName::Bound(place @ BindingPlace::PublicLocal(_), ty, true), site) =>
        BoundName::Bound(BindingPlace::MutableAt(site, place), ty, true);
    forward_mutable_capture: (BoundName::Bound(place @ BindingPlace::MutableAt(_, _), ty, true), site) =>
        BoundName::Bound(BindingPlace::MutableAt(site, place), ty, true);
    captured_storage: (BoundName::Bound(place @ BindingPlace::Storage(_), ty, mutable), _) =>
        BoundName::Bound(CapturePlace(place), ty, mutable);
    captured_aggregate_element: (BoundName::Bound(place @ BindingPlace::Element(_, _, _), ty, mutable), _) =>
        BoundName::Bound(CapturePlace(place), ty, mutable);
    captured_abi_receiver: (BoundName::Bound(BindingPlace::AbiView(source, source_type, narrow_site), ty, mutable), _) =>
        BoundName::Bound(BindingPlace::AbiView(CapturePlace(source), source_type, narrow_site), ty, mutable);
    #[k::equation(owise)]
    visible_declaration: (binding, _) => binding;
}

#[k::function(total)]
fn CapturePlace(place: k::Term<Place>) -> k::Term<Place>;

k::equations! {
    for CapturePlace;
    already_captured: (place @ BindingPlace::Capture(_)) => place;
    #[k::equation(owise)]
    enclosing_place: (place) => BindingPlace::Capture(place);
}

#[k::function(partial, internal)]
pub fn CollectHandlers(handlers: k::Term<List<HandlerPlan>>, index: k::Term<Int>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CollectHandler(handler: k::Term<HandlerPlan>, solution: k::Term<Solution>) -> k::Term<Solution>;

k::equations! {
    for CollectHandlers;
    #[k::requires(index < list::size(handlers))]
    infer_handler: (handlers, index, solution) =>
        CollectHandlers(handlers, index + 1, CollectHandler(list::get(handlers, index), solution));
    #[k::requires(index == list::size(handlers))]
    done_inference: (handlers, index, solution) => solution;
}

k::equations! {
    for CollectHandler;
    infer_handler_body: (PlannedHandler::Ready(_, _, result, body, _), solution) =>
        ClassifyMismatch(solution, Equate(BlockResult(body), Expected::Fixed(result), Collect(body, solution)),
            "effect-handler-result-mismatch");
    invalid_handler_binding: (PlannedHandler::Rejected(reason), solution) => WithError(solution, reason);
    unsupported_handler_binding: (PlannedHandler::Unsupported(), solution) => solution;
}

#[k::function(partial, internal)]
pub fn ValidateHandlers(handlers: k::Term<List<HandlerPlan>>, index: k::Term<Int>, types: k::Term<Substitution>) -> k::Term<PlanValidity>;

#[k::function(partial, internal)]
pub fn ValidateHandler(handler: k::Term<HandlerPlan>, types: k::Term<Substitution>) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateHandlers;
    #[k::requires(index < list::size(handlers))]
    validate_next_handler: (handlers, index, types) =>
        Follow(ValidateHandler(list::get(handlers, index), types), ValidateHandlers(handlers, index + 1, types));
    #[k::requires(index == list::size(handlers))]
    done_validation: (handlers, index, types) => Validity::Ready();
}

k::equations! {
    for ValidateHandler;
    validate_handler_body: (PlannedHandler::Ready(_, _, _, body, _), types) => Validate(body, types);
    reject_handler: (PlannedHandler::Rejected(reason), _) => Validity::Invalid(reason);
    unsupported_handler: (PlannedHandler::Unsupported(), _) => Validity::Unsupported();
}

#[k::function(partial, internal)]
pub fn TypedHandlers(
    handlers: k::Term<List<HandlerPlan>>, index: k::Term<Int>, types: k::Term<Substitution>, parent: k::Term<BodySlots>,
) -> k::Term<List<TypedHandler>>;

#[k::function(partial)]
fn TypedHandlerOf(handler: k::Term<HandlerPlan>, types: k::Term<Substitution>, parent: k::Term<BodySlots>) -> k::Term<TypedHandler>;

#[k::function(partial)]
fn TypedHandlerIn(
    effect: k::Term<EffectIdentity>, params: k::Term<List<TypedParameter>>, result: k::Term<ValueType>, body: k::Term<Plan>,
    types: k::Term<Substitution>, parent: k::Term<BodySlots>, slots: k::Term<BodySlots>,
) -> k::Term<TypedHandler> {
    PublishHandler(effect, params, result, HandlerCaptures(slots, types, parent), TypedBlockOf(body, types, slots))
}

#[k::function(partial)]
fn PublishHandler(
    effect: k::Term<EffectIdentity>, params: k::Term<List<TypedParameter>>, result: k::Term<ValueType>,
    captures: k::Term<List<CaptureSource>>, body: k::Term<TypedBody>,
) -> k::Term<TypedHandler>;

k::equations! {
    for TypedHandlers;
    #[k::requires(index < list::size(handlers))]
    emit_next_handler: (handlers, index, types, parent) => list::concat(list::item(TypedHandlerOf(list::get(handlers, index), types, parent)),
        TypedHandlers(handlers, index + 1, types, parent));
    #[k::requires(index == list::size(handlers))]
    done_handlers: (handlers, index, _, _) => [];
}

k::equations! {
    for TypedHandlerOf;
    typed_handler_body: (PlannedHandler::Ready(effect, params, result, body, site), types, parent) =>
        TypedHandlerIn(effect, params, result, body, types, parent, HandlerSlots(site, list::size(params), body, parent));
}

k::equations! {
    for PublishHandler;
    no_captures: (effect, params, result, [], body) => Handler::Clause(effect, params, result, body);
    #[k::requires(list::size(captures) > 0)]
    captured_scalars: (effect, params, result, captures, body) => Handler::CapturingClause(effect, params, result, captures, body);
}
