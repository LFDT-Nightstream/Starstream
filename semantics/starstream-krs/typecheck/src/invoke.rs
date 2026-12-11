//! Check callable arguments and resolve resource operations by concrete declaration.

use crate::host::IsRuntimeCallee;
use crate::names::IdentifierText;
use crate::parameters::ParameterTypes;
use crate::plan::{ExpressionOrigin, PlanBorrowedValue, PlanValue, ValueBindings, ValueScope, WithError,
    Binding, BindingName, BindingPlace, BoundName, CalleeResultIsKnown, Child, Collect, Pending, Plan, PlanCoercibleValue,
    Qualified,
};
use crate::record::{RecordSelection, SelectRecordField, SelectedField};
use crate::types::{ClassifyMismatch, Equate, Expected, Problem, Resolved, Solution, Solved, Substitution, TypeRef};
use k::builtin::{Bool, Int, List, Map, kequal, list, map, string};
use starstream_syntax::{ActualArguments, Arguments, PrimitiveType, SourceExpr, SourceIdentifier};
use starstream_typed_ast::abi::{AbiMethod, TypedAbiMethod};
use starstream_typed_ast::aggregate::Payload;
use starstream_typed_ast::call::{CallTarget, Callee, DeclarationId, Origin, SourceOrigin};
use starstream_typed_ast::token::{TokenAction, TokenOperation};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{CheckedResult, ResultType};

#[k::function(partial, internal)]
pub fn FindBinding(
    scope: k::Term<Map<BindingName, Binding>>,
    name: k::Term<BindingName>,
) -> k::Term<Binding> {
    map::get_or_default(scope, name, BoundName::Missing())
}

#[k::function(partial, internal)]
pub fn FindCallName(
    name: k::Term<SourceIdentifier>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding> {
    ResolveCallName(IdentifierText(name), FindBinding(scope, IdentifierText(name)), scope)
}

#[k::function(partial, internal)]
pub fn ResolveCallName(
    name: k::Term<string::String>,
    binding: k::Term<Binding>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding>;

k::equations! {
    for ResolveCallName;
    event_fallback: (name, BoundName::Missing(), scope) => FindBinding(scope, Qualified::Event(name));
    #[k::equation(owise)]
    lexical_call_target: (_, binding, _) => binding;
}

#[k::function(partial, internal)]
pub fn NamespaceMember(
    namespace: k::Term<Binding>,
    member: k::Term<BindingName>,
) -> k::Term<Binding>;

k::equations! {
    for NamespaceMember;
    find_namespace_member: (BoundName::Namespace(exports), name) => FindBinding(exports, name);
}

#[k::function(partial, internal)]
pub fn PlanNamedCall(
    binding: k::Term<Binding>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan> {
    if kequal::eq(binding, BoundName::Missing()) {
        Pending::Error("unbound-name")
    } else {
        PlanFunctionCall(binding, args, expected, scope, site)
    }
}

#[k::function(partial, internal)]
pub fn PlanFunctionCall(
    binding: k::Term<Binding>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanFunctionCall;
    missing_runtime_keyword: (BoundName::Bound(BindingPlace::Function(Callee::Host(_), _), _, _), _, _, _, _) =>
        Pending::Error("runtime-required");
    #[k::requires(!IsRuntimeCallee(callee))]
    resolved_function: (BoundName::Bound(BindingPlace::Function(callee, parameters), actual, _), args, expected, scope, site) =>
        Pending::Invoke(callee, PlanInvocationArguments(args, parameters, scope, site, callee), actual, expected);
    missing_raise_keyword: (BoundName::Bound(BindingPlace::Effect(_, _), _, _), _, _, _, _) => Pending::Error("raise-required");
    missing_emit_keyword: (BoundName::Bound(BindingPlace::Event(_, _), _, _), _, _, _, _) => Pending::Error("emit-required");
    missing_abi_method: (BoundName::MissingAbiMethod(), _, _, _, _) => Pending::Error("abi-method-not-found");
    invalid_member_receiver: (BoundName::InvalidMemberReceiver(), _, _, _, _) => Pending::Error("field-access-requires-record");
    #[k::equation(owise)]
    non_callable: (_, _, _, _, _) => Pending::Error("not-callable");
}

#[k::function(total, internal)]
pub fn ArgumentCount(arguments: k::Term<Arguments>) -> k::Term<Int>;

k::equations! {
    for ArgumentCount;
    count_next_argument: (ActualArguments::More(_, rest)) => 1 + ArgumentCount(rest);
    count_trailing_argument: (ActualArguments::Trailing(_)) => 1;
    #[k::equation(owise)]
    count_final_argument: (_) => 1;
}

#[k::function(total, internal)]
pub fn PlanNoArguments(
    callee: k::Term<CallTarget>,
    parameters: k::Term<List<ValueType>>,
    actual: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
) -> k::Term<Plan> {
    if list::size(parameters) == 0 {
        Pending::Invoke(callee, [], actual, expected)
    } else {
        // The lexical receiver-use check needs the resolved target even when arity fails.
        Pending::Invoke(callee, list::item(Pending::Error("call-argument-count")), actual, expected)
    }
}

#[k::function(partial, internal)]
pub fn PlanCallArguments(
    source: k::Term<Arguments>,
    parameters: k::Term<List<ValueType>>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<List<Plan>> {
    PrepareArguments(source, parameters, scope, site, ArgumentSite::WithoutTarget())
}

#[k::function(partial, internal)]
pub fn PlanInvocationArguments(
    source: k::Term<Arguments>, parameters: k::Term<List<ValueType>>, scope: k::Term<ValueScope>,
    site: k::Term<Int>, callee: k::Term<CallTarget>,
) -> k::Term<List<Plan>> {
    PrepareArguments(source, parameters, scope, site, ArgumentSite::Target(callee))
}

k::sorts! { ArgumentContext; }

#[k::constructors(sort = ArgumentContext, result = k::KResult)]
enum ArgumentSite {
    #[k::syntax("#argumentWithoutTarget")]
    WithoutTarget(),
    #[k::syntax("#argumentForTarget({callee})")]
    Target { callee: CallTarget },
}

#[k::function(partial)]
fn PrepareArguments(
    source: k::Term<Arguments>, parameters: k::Term<List<ValueType>>, scope: k::Term<ValueScope>,
    site: k::Term<Int>, target: k::Term<ArgumentContext>,
) -> k::Term<List<Plan>> {
    if ArgumentCount(source) == list::size(parameters) {
        PlanMatchedArguments(source, parameters, 0, scope, site, target)
    } else {
        list::item(Pending::Error("call-argument-count"))
    }
}

#[k::function(partial)]
fn PlanMatchedArguments(
    source: k::Term<Arguments>,
    parameters: k::Term<List<ValueType>>,
    index: k::Term<Int>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
    target: k::Term<ArgumentContext>,
) -> k::Term<List<Plan>>;

k::equations! {
    for PlanMatchedArguments;
    #[k::requires(index < list::size(parameters))]
    next_argument: (ActualArguments::More(value, rest), parameters, index, scope, site, target) =>
        list::concat(list::item(PlanArgument(value, list::get(parameters, index), scope, Child(site, 1), target, index + 1)),
            PlanMatchedArguments(rest, parameters, index + 1, scope, Child(site, 2), target));
    #[k::requires(index + 1 == list::size(parameters))]
    trailing_argument: (ActualArguments::Trailing(value), parameters, index, scope, site, target) =>
        list::item(PlanArgument(value, list::get(parameters, index), scope, Child(site, 1), target, index + 1));
    #[k::equation(owise)]
    incorrect_arity: (_, _, _, _, _, _) => list::item(Pending::Error("call-argument-count"));
}

#[k::equation]
#[k::requires(index + 1 == list::size(parameters))]
fn last_argument(
    value: SourceExpr,
    parameters: List,
    index: Int,
    scope: ValueScope,
    site: Int,
    target: ArgumentContext,
    k::term![PlanMatchedArguments(value, parameters, index, scope, site, target)]: k::Term<List>,
) -> k::Term<List> {
    list::item(PlanArgument(value, list::get(parameters, index), scope, Child(site, 1), target, index + 1))
}

#[k::function(partial)]
fn PlanArgument(
    value: k::Term<SourceExpr>, ty: k::Term<ValueType>, scope: k::Term<ValueScope>, site: k::Term<Int>,
    target: k::Term<ArgumentContext>, position: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanArgument;
    token_holder: (value, ty, scope, site, target @ ArgumentSite::Target(Callee::TokenOperation(_)), position) =>
        LocateArgument(PlanBorrowedValue(value, Expected::Fixed(ty), scope, site), target, position, ExpressionOrigin(value));
    #[k::equation(owise)]
    coercible_argument: (value, ty, scope, site, target, position) =>
        LocateArgument(PlanCoercibleValue(value, Expected::Fixed(ty), scope, site), target, position, ExpressionOrigin(value));
}

#[k::function(total)]
fn LocateArgument(
    value: k::Term<Plan>, target: k::Term<ArgumentContext>, position: k::Term<Int>, origin: k::Term<SourceOrigin>,
) -> k::Term<Plan>;

k::equations! {
    for LocateArgument;
    source_argument: (value, ArgumentSite::Target(callee), position, origin @ Origin::Span(_, _, _)) =>
        Pending::LocatedArgument(value, callee, position, origin);
    #[k::equation(owise)]
    unlocated_argument: (value, _, _, _) => value;
}

#[k::function(total, internal)]
pub fn AttributeArgumentMismatch(
    before: k::Term<Solution>, after: k::Term<Solution>, callee: k::Term<CallTarget>,
    position: k::Term<Int>, origin: k::Term<SourceOrigin>,
) -> k::Term<Solution>;

k::equations! {
    for AttributeArgumentMismatch;
    mismatched_argument: (Solved::Yes(_, _), Solved::Error("type-mismatch", progress), callee, position, origin) =>
        Solved::Error(Problem::At(Problem::ArgumentMismatch(callee, position), origin), progress);
    #[k::equation(owise)]
    other_argument_result: (_, after, _, _, _) => after;
}

#[k::function(partial, internal)]
pub fn CollectCallArguments(
    arguments: k::Term<List<Plan>>,
    index: k::Term<Int>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CollectCallArguments;
    #[k::requires(index < list::size(arguments))]
    check_argument: (arguments, index, solution) =>
        CollectCallArguments(arguments, index + 1,
            ClassifyMismatch(solution, Collect(list::get(arguments, index), solution), "call-argument-type"));
    #[k::requires(index == list::size(arguments))]
    no_more_arguments: (arguments, index, solution) => solution;
}

#[k::function(partial, internal)]
pub fn PlanConstructorCall(
    utxo: k::Term<SourceIdentifier>,
    name: k::Term<SourceIdentifier>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan> {
    if HasConstructorOwner(utxo, ValueBindings(scope)) {
        PlanFunctionCall(FindConstructor(utxo, name, ValueBindings(scope)), args, expected, scope, site)
    } else {
        Pending::UnknownNamespace(IdentifierText(utxo))
    }
}

#[k::function(partial)]
fn HasConstructorOwner(
    owner: k::Term<SourceIdentifier>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool> {
    HasConstructorNamespace(FindBinding(scope, Qualified::Type(IdentifierText(owner))), scope)
}

#[k::function(total)]
fn HasConstructorNamespace(binding: k::Term<Binding>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<Bool>;

k::equations! {
    for HasConstructorNamespace;
    published_utxo_constructor_namespace: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Resource(owner)), _), scope) =>
        map::in_keys(Qualified::ConstructorNamespace(owner), scope);
    published_token_constructor_namespace: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::ConcreteToken(owner)), _), scope) =>
        map::in_keys(Qualified::ConstructorNamespace(owner), scope);
    absent_constructor_type: (BoundName::Missing(), _) => false;
    #[k::equation(owise)]
    other_constructor_type: (_, _) => true;
}

#[k::function(partial, internal)]
pub fn ResourceConstructorNamespace(
    owner: k::Term<DeclarationId>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding> {
    FindBinding(scope, Qualified::ConstructorNamespace(owner))
}

#[k::function(partial)]
fn FindResourceConstructor(namespace: k::Term<Binding>, name: k::Term<SourceIdentifier>) -> k::Term<Binding>;

k::equations! {
    for FindResourceConstructor;
    constructor_name: (BoundName::Namespace(constructors), name) => FindBinding(constructors, IdentifierText(name));
    missing_constructor_namespace: (BoundName::Missing(), _) => BoundName::Missing();
}

#[k::function(partial, internal)]
pub fn PlanConstructorWithoutArguments(
    utxo: k::Term<SourceIdentifier>,
    name: k::Term<SourceIdentifier>,
    expected: k::Term<TypeRef>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Plan> {
    if HasConstructorOwner(utxo, scope) {
        PlanConstructorWithoutValues(FindConstructor(utxo, name, scope), expected)
    } else {
        Pending::UnknownNamespace(IdentifierText(utxo))
    }
}

#[k::function(partial, internal)]
pub fn PlanConstructorWithoutValues(
    binding: k::Term<Binding>,
    expected: k::Term<TypeRef>,
) -> k::Term<Plan>;

k::equations! {
    for PlanConstructorWithoutValues;
    known_constructor: (BoundName::Bound(BindingPlace::Function(callee, parameters), actual, _), expected) =>
        PlanNoArguments(callee, parameters, actual, expected);
    missing_nullary_abi_method: (BoundName::MissingAbiMethod(), _) => Pending::Error("abi-method-not-found");
    invalid_nullary_receiver: (BoundName::InvalidMemberReceiver(), _) => Pending::Error("field-access-requires-record");
    #[k::equation(owise)]
    unknown_constructor: (_, _) => Pending::Error("unknown-constructor");
}

#[k::function(partial, internal)]
pub fn FindConstructor(
    utxo: k::Term<SourceIdentifier>,
    name: k::Term<SourceIdentifier>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding> {
    FindResourceCallable(
        FindBinding(scope, Qualified::Type(IdentifierText(utxo))),
        name,
        scope,
    )
}

#[k::function(partial, internal)]
pub fn FindResourceCallable(
    owner: k::Term<Binding>,
    name: k::Term<SourceIdentifier>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding>;

k::equations! {
    for FindResourceCallable;
    concrete_constructor: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Resource(owner)), _), name, scope) =>
        FindResourceConstructor(ResourceConstructorNamespace(owner, scope), name);
    token_mint: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::ConcreteToken(owner)), _), name, scope) =>
        FindResourceConstructor(ResourceConstructorNamespace(owner, scope), name);
    missing_constructor_type: (BoundName::Missing(), _, _) => BoundName::Missing();
}

#[k::function(partial, internal)]
pub fn PlanMethodCall(
    receiver: k::Term<Plan>,
    receiver_type: k::Term<TypeRef>,
    name: k::Term<SourceIdentifier>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan> {
    PlanMethodWithBinding(FindMethod(receiver, name, ValueBindings(scope)), receiver, receiver_type, name, args, expected, scope, site)
}

#[k::function(partial)]
fn PlanMethodWithBinding(
    binding: k::Term<Binding>, receiver: k::Term<Plan>, receiver_type: k::Term<TypeRef>,
    name: k::Term<SourceIdentifier>, args: k::Term<Arguments>, expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>, site: k::Term<Int>,
) -> k::Term<Plan>;
k::equations! {
    for PlanMethodWithBinding;
    known_method_signature: (binding @ BoundName::Bound(BindingPlace::Function(_, _), _, _), receiver, _, _, args, expected, scope, site) =>
        BindReceiver(receiver, PlanFunctionCall(binding, args, expected, scope, site));
    #[k::equation(owise)]
    method_requires_receiver_check: (_, receiver, receiver_type, name, args, expected, scope, site) =>
        Pending::DeferredMethod(receiver, receiver_type, IdentifierText(name), ValueBindings(scope),
            PrepareNamedMethodArguments(IdentifierText(name), args, scope, site), expected);
}

#[k::function(partial, internal)]
pub fn PlanMethodWithoutArguments(
    receiver: k::Term<Plan>,
    receiver_type: k::Term<TypeRef>,
    name: k::Term<SourceIdentifier>,
    expected: k::Term<TypeRef>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Plan> {
    PlanNullaryMethodWithBinding(FindMethod(receiver, name, scope), receiver, receiver_type, name, expected, scope)
}

#[k::function(partial)]
fn PlanNullaryMethodWithBinding(
    binding: k::Term<Binding>, receiver: k::Term<Plan>, receiver_type: k::Term<TypeRef>,
    name: k::Term<SourceIdentifier>, expected: k::Term<TypeRef>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Plan>;
k::equations! {
    for PlanNullaryMethodWithBinding;
    known_nullary_method_signature: (binding @ BoundName::Bound(BindingPlace::Function(_, _), _, _), receiver, _, _, expected, _) =>
        BindReceiver(receiver, PlanConstructorWithoutValues(binding, expected));
    #[k::equation(owise)]
    nullary_method_requires_receiver_check: (_, receiver, receiver_type, name, expected, scope) =>
        Pending::DeferredMethod(receiver, receiver_type, IdentifierText(name), scope, [], expected);
}

// The argument subplans and their lexical slots do not depend on a receiver's
// member signature. Only their boundary constraints wait for member resolution.
k::sorts! { MethodArgument; }

#[k::constructors(sort = MethodArgument, result = k::KResult, internal)]
pub enum PreparedMethodArgument {
    #[k::syntax("#methodArgument({actual}, {value})")]
    Value { actual: TypeRef, value: Plan },
    #[k::syntax("#methodHolderArgument({actual}, {value}, {holder})")]
    Holder { actual: TypeRef, value: Plan, holder: Plan },
}

#[k::function(partial)]
fn PrepareHolderArgument(value: k::Term<SourceExpr>, scope: k::Term<ValueScope>, site: k::Term<Int>) -> k::Term<MethodArgument> {
    let actual = Expected::Inferred(Child(site, 1));
    PreparedMethodArgument::Holder(actual, PlanValue(value, actual, scope, Child(site, 2)),
        PlanBorrowedValue(value, Expected::Fixed(AggregateType::AnyUtxo()), scope, Child(site, 2)))
}

#[k::function(partial)]
fn PrepareNamedMethodArguments(
    name: k::Term<string::String>, args: k::Term<Arguments>, scope: k::Term<ValueScope>, site: k::Term<Int>,
) -> k::Term<List<MethodArgument>>;

k::equations! {
    for PrepareNamedMethodArguments;
    #[k::requires(IsTokenOperationName(name))]
    trailing_holder: (name, ActualArguments::Trailing(value), scope, site) =>
        list::item(PrepareHolderArgument(value, scope, Child(site, 1)));
    #[k::equation(owise)]
    other_method_arguments: (_, args, scope, site) => PrepareMethodArguments(args, scope, site);
}

#[k::equation]
#[k::requires(IsTokenOperationName(name))]
fn single_holder(
    name: string::String, value: SourceExpr, scope: ValueScope, site: Int,
    k::term![PrepareNamedMethodArguments(name, value, scope, site)]: k::Term<List>,
) -> k::Term<List> {
    list::item(PrepareHolderArgument(value, scope, Child(site, 1)))
}

#[k::function(total)]
fn IsTokenOperationName(name: k::Term<string::String>) -> k::Term<Bool> {
    string::eq(name, "attach") || string::eq(name, "detach")
}

#[k::function(partial)]
fn PrepareMethodArgument(value: k::Term<SourceExpr>, scope: k::Term<ValueScope>, site: k::Term<Int>) -> k::Term<MethodArgument> {
    let actual = Expected::Inferred(Child(site, 1));
    PreparedMethodArgument::Value(actual, PlanValue(value, actual, scope, Child(site, 2)))
}

#[k::function(partial)]
fn PrepareMethodArguments(args: k::Term<Arguments>, scope: k::Term<ValueScope>, site: k::Term<Int>) -> k::Term<List<MethodArgument>>;

k::equations! {
    for PrepareMethodArguments;
    leading_argument: (ActualArguments::More(value, rest), scope, site) =>
        list::concat(list::item(PrepareMethodArgument(value, scope, Child(site, 1))),
            PrepareMethodArguments(rest, scope, Child(site, 2)));
    prepare_trailing_method_argument: (ActualArguments::Trailing(value), scope, site) =>
        list::item(PrepareMethodArgument(value, scope, Child(site, 1)));
}

#[k::equation]
fn final_method_argument(
    value: SourceExpr, scope: ValueScope, site: Int,
    k::term![PrepareMethodArguments(value, scope, site)]: k::Term<List>,
) -> k::Term<List> {
    list::item(PrepareMethodArgument(value, scope, Child(site, 1)))
}

#[k::function(partial)]
fn BindMethodArgument(callee: k::Term<CallTarget>, argument: k::Term<MethodArgument>, parameter: k::Term<ValueType>) -> k::Term<Plan>;

k::equations! {
    for BindMethodArgument;
    bind_method_argument: (_, PreparedMethodArgument::Value(actual, value), parameter) =>
        Pending::ResourceCoercion(value, actual, parameter);
    bind_token_holder: (Callee::TokenOperation(_), PreparedMethodArgument::Holder(_, _, holder), _) => holder;
    #[k::equation(owise)]
    bind_holder_named_argument: (_, PreparedMethodArgument::Holder(actual, value, _), parameter) =>
        Pending::ResourceCoercion(value, actual, parameter);
}

#[k::function(partial)]
fn BindMethodArguments(
    callee: k::Term<CallTarget>, arguments: k::Term<List<MethodArgument>>, parameters: k::Term<List<ValueType>>, index: k::Term<Int>,
) -> k::Term<List<Plan>>;

k::equations! {
    for BindMethodArguments;
    #[k::requires(index < list::size(arguments))]
    bind_next_method_argument: (callee, arguments, parameters, index) =>
        list::concat(list::item(BindMethodArgument(callee, list::get(arguments, index), list::get(parameters, index))),
            BindMethodArguments(callee, arguments, parameters, index + 1));
    #[k::requires(index == list::size(arguments))]
    all_arguments_bound: (_, arguments, _, index) => [];
}

#[k::function(partial, internal)]
pub fn ResolveDeferredMethod(plan: k::Term<Plan>, types: k::Term<Substitution>) -> k::Term<Plan>;

k::equations! {
    for ResolveDeferredMethod;
    resolve_on_receiver_type: (Pending::DeferredMethod(receiver, ty, name, scope, args, expected), types) =>
        ResolveReceiverMethod(Resolved(ty, types), receiver, name, scope, args, expected, types);
}

#[k::function(partial)]
fn ResolveReceiverMethod(
    ty: k::Term<ValueType>, receiver: k::Term<Plan>, name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>, args: k::Term<List<MethodArgument>>, expected: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<Plan>;

k::equations! {
    for ResolveReceiverMethod;
    open_receiver_type: (AggregateType::Variable(_), receiver, _, _, _, _, types) =>
        ClassifyOpenReceiver(CalleeResultIsKnown(receiver, types));
    record_callee: (ty @ AggregateType::Record(_), _, name, _, _, _, _) =>
        RejectRecordFieldCall(SelectRecordField(Expected::Fixed(ty), name));
    #[k::equation(owise)]
    select_receiver_member: (ty, receiver, name, scope, args, expected, _) =>
        BindPreparedMethod(FindMethodOnType(ty, name, scope), receiver, args, expected);
}

#[k::function(total)]
fn ClassifyOpenReceiver(known: k::Term<Bool>) -> k::Term<Plan>;

k::equations! {
    for ClassifyOpenReceiver;
    // A checked result can still have an open type, as with a trap.
    known_nonmember_receiver: (true) => Pending::Error("field-access-requires-record");
    unresolved_receiver: (false) => Pending::Unsupported();
}

#[k::function(partial)]
fn RejectRecordFieldCall(field: k::Term<RecordSelection>) -> k::Term<Plan>;

k::equations! {
    for RejectRecordFieldCall;
    record_field_missing: (SelectedField::Invalid(reason)) => Pending::Error(reason);
    record_value_not_callable: (SelectedField::Found(_, _)) => Pending::Error("not-callable");
}

#[k::function(partial)]
fn BindPreparedMethod(
    binding: k::Term<Binding>, receiver: k::Term<Plan>,
    arguments: k::Term<List<MethodArgument>>, expected: k::Term<TypeRef>,
) -> k::Term<Plan>;

k::equations! {
    for BindPreparedMethod;
    #[k::requires(list::size(args) == list::size(parameters))]
    known_method: (BoundName::Bound(BindingPlace::Function(callee, parameters), actual, _), receiver, args, expected) =>
        Pending::Method(receiver, callee, BindMethodArguments(callee, args, parameters, 0), actual, expected);
    #[k::requires(list::size(args) != list::size(parameters))]
    wrong_arity: (BoundName::Bound(BindingPlace::Function(callee, parameters), actual, _), receiver, args, expected) =>
        Pending::Method(receiver, callee, list::item(Pending::Error("call-argument-count")), actual, expected);
    missing_method: (BoundName::MissingAbiMethod(), _, _, _) => Pending::Error("abi-method-not-found");
    #[k::equation(owise)]
    receiver_has_no_members: (_, _, _, _) => Pending::Error("field-access-requires-record");
}

#[k::function(partial, internal)]
pub fn CheckDeferredMethod(plan: k::Term<Plan>, solution: k::Term<Solution>) -> k::Term<Solution>;

k::equations! {
    for CheckDeferredMethod;
    receiver_error: (_, failure @ Solved::Error(_, _)) => failure;
    receiver_ready: (plan, solution @ Solved::Yes(types, _)) => CheckMethod(ResolveDeferredMethod(plan, types), solution);
}

#[k::function(partial, internal)]
pub fn CheckMethod(plan: k::Term<Plan>, solution: k::Term<Solution>) -> k::Term<Solution>;

k::equations! {
    for CheckMethod;
    accepted_member: (Pending::Method(receiver, _, args, actual, expected), solution) =>
        Equate(actual, expected, CollectCallArguments(args, 0,
            crate::abi::RecordNarrowedCall(receiver, solution)));
    missing_member: (Pending::Error(reason), solution) => WithError(solution, reason);
    unresolved_member: (Pending::Unsupported(), solution) =>
        WithError(solution, "unsupported-deferred-method-receiver");
}

#[k::function(partial, internal)]
pub fn FindMethod(
    receiver: k::Term<Plan>,
    name: k::Term<SourceIdentifier>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding>;

k::equations! {
    for FindMethod;
    narrowed_receiver: (Pending::NarrowedReceiver(_, _, Expected::Fixed(ty), _, _), name, scope) =>
        FindMethodOnType(ty, IdentifierText(name), scope);
    referenced_receiver: (Pending::Reference(_, Expected::Fixed(ty), _), name, scope) =>
        FindMethodOnType(ty, IdentifierText(name), scope);
    invoked_receiver: (Pending::Invoke(_, _, Expected::Fixed(ty), _), name, scope) =>
        FindMethodOnType(ty, IdentifierText(name), scope);
    returned_receiver: (Pending::CallValue(_, Expected::Fixed(ty), _, _), name, scope) =>
        FindMethodOnType(ty, IdentifierText(name), scope);
    method_result_receiver: (Pending::Method(_, _, _, Expected::Fixed(ty), _), name, scope) =>
        FindMethodOnType(ty, IdentifierText(name), scope);
    grouped_receiver: (Pending::Group(receiver), name, scope) => FindMethod(receiver, name, scope);
    #[k::equation(owise)]
    no_typed_receiver: (_, _, _) => BoundName::Missing();
}

#[k::function(partial, internal)]
pub fn FindMethodOnType(ty: k::Term<ValueType>, name: k::Term<string::String>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<Binding>;

k::equations! {
    for FindMethodOnType;
    erased_utxo: (AggregateType::AnyUtxo(), _, _) => BoundName::InvalidMemberReceiver();
    concrete_utxo: (AggregateType::Resource(owner), name, scope) =>
        map::get_or_default(scope, Qualified::Method(owner, name), BoundName::MissingAbiMethod());
    erased_token: (AggregateType::AnyToken(), name, _) => FindTokenOperation(name);
    concrete_token: (AggregateType::ConcreteToken(owner), name, scope) => FindConcreteTokenMethod(owner, name, scope);
    nominal_abi: (AggregateType::Abi(declaration), name, scope) =>
        ResolveAbiMethod(FindBinding(scope, Qualified::AbiIdentity(declaration)), name);
    #[k::equation(owise)]
    unrelated_type: (_, _, _) => BoundName::Missing();
}

#[k::function(partial, internal)]
pub fn ResolveAbiMethod(binding: k::Term<Binding>, name: k::Term<string::String>) -> k::Term<Binding>;

k::equations! {
    for ResolveAbiMethod;
    known_abi: (BoundName::Bound(BindingPlace::AbiDeclaration(methods), _, _), name) =>
        FindAbiMethod(methods, 0, name);
    #[k::equation(owise)]
    unavailable_abi: (_, _) => BoundName::MissingAbiMethod();
}

#[k::function(partial, internal)]
pub fn FindAbiMethod(
    methods: k::Term<List<TypedAbiMethod>>, index: k::Term<Int>, name: k::Term<string::String>,
) -> k::Term<Binding>;

#[k::function(partial, internal)]
pub fn MatchAbiMethod(
    method: k::Term<TypedAbiMethod>, methods: k::Term<List<TypedAbiMethod>>,
    index: k::Term<Int>, name: k::Term<string::String>,
) -> k::Term<Binding>;

k::equations! {
    for FindAbiMethod;
    #[k::requires(index < list::size(methods))]
    next_abi_method: (methods, index, name) => MatchAbiMethod(list::get(methods, index), methods, index, name);
    #[k::requires(index == list::size(methods))]
    exhausted_abi_methods: (methods, index, _) => BoundName::MissingAbiMethod();
}

k::equations! {
    for MatchAbiMethod;
    #[k::requires(string::eq(candidate, name))]
    found_abi_method: (AbiMethod::Method(candidate, parameters, result), _, _, name) =>
        BoundName::Bound(BindingPlace::Function(Callee::AbiMethod(name), ParameterTypes(parameters, 0)),
            Expected::Fixed(AbiMethodResult(result)), false);
    #[k::requires(string::ne(candidate, name))]
    other_abi_method: (AbiMethod::Method(candidate, _, _), methods, index, name) =>
        FindAbiMethod(methods, index + 1, name);
}

#[k::function(total, internal)]
pub fn AbiMethodResult(result: k::Term<CheckedResult>) -> k::Term<ValueType>;

k::equations! {
    for AbiMethodResult;
    unit_abi_result: (ResultType::Unit()) => AggregateType::Unit();
    tuple_abi_result: (ResultType::Tuple(members)) => AggregateType::Tuple(members);
    record_abi_result: (ResultType::Record(fields)) => AggregateType::Record(fields);
    enum_abi_result: (ResultType::Enum(representation, variants)) => AggregateType::Enum(representation, variants);

    concrete_utxo_abi_result: (ResultType::Resource(declaration)) => AggregateType::Resource(declaration);
    erased_utxo_abi_result: (ResultType::AnyUtxo()) => AggregateType::AnyUtxo();
    nominal_abi_result: (ResultType::Abi(declaration)) => AggregateType::Abi(declaration);
}

#[k::equation]
fn scalar_abi_result(
    result: PrimitiveType, k::term![AbiMethodResult(result)]: k::Term<ValueType>,
) -> k::Term<ValueType> {
    result
}

#[k::function(partial, internal)]
pub fn FindConcreteTokenMethod(owner: k::Term<starstream_typed_ast::call::DeclarationId>, name: k::Term<string::String>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<Binding> {
    if map::in_keys(Qualified::Method(owner, name), scope) {
        map::get(scope, Qualified::Method(owner, name))
    } else {
        FindTokenOperation(name)
    }
}

#[k::function(total, internal)]
pub fn FindTokenOperation(name: k::Term<string::String>) -> k::Term<Binding> {
    if string::eq(name, "attach") {
        TokenOperationBinding(TokenAction::Attach())
    } else if string::eq(name, "detach") {
        TokenOperationBinding(TokenAction::Detach())
    } else {
        BoundName::MissingAbiMethod()
    }
}

#[k::function(total, internal)]
pub fn TokenOperationBinding(operation: k::Term<TokenOperation>) -> k::Term<Binding> {
    BoundName::Bound(BindingPlace::Function(Callee::TokenOperation(operation), list::item(AggregateType::AnyUtxo())),
        Expected::Fixed(AggregateType::Unit()), false)
}

#[k::function(partial, internal)]
pub fn BindReceiver(receiver: k::Term<Plan>, call: k::Term<Plan>) -> k::Term<Plan>;

k::equations! {
    for BindReceiver;
    method_receiver: (receiver, Pending::Invoke(callee, args, actual, expected)) =>
        Pending::Method(receiver, callee, args, actual, expected);
    unresolved_receiver_namespace: (Pending::UnknownNamespace(name), Pending::Error(_)) =>
        Pending::UnknownNamespace(name);
    failed_grouped_receiver: (Pending::Group(receiver), failure @ Pending::Error(_)) =>
        BindReceiver(receiver, failure);
    #[k::equation(owise)]
    invalid_method: (_, Pending::Error(reason)) => Pending::Error(reason);
}

#[k::function(total, internal)]
pub fn MethodReceiver(receiver: k::Term<Plan>) -> k::Term<Plan>;

k::equations! {
    for MethodReceiver;
    grouped_method_receiver: (Pending::Group(receiver)) => MethodReceiver(receiver);
    #[k::equation(owise)]
    original_method_receiver: (receiver) => receiver;
}

#[k::function(partial, internal)]
pub fn PlanEventCall(
    name: k::Term<SourceIdentifier>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan> {
    EmitWithArguments(
        FindCallName(name, ValueBindings(scope)),
        args,
        expected,
        scope,
        site,
    )
}

#[k::function(partial, internal)]
pub fn EmitWithArguments(
    binding: k::Term<Binding>,
    args: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for EmitWithArguments;
    resolved_event: (BoundName::Bound(BindingPlace::Event(event, parameters), _, _), args, expected, scope, site) =>
        Pending::Emit(event, PlanCallArguments(args, parameters, scope, site), expected);
    #[k::equation(owise)]
    invalid_emit_target: (binding, _, _, _, _) => InvalidEmit(binding);
}

#[k::function(partial, internal)]
pub fn PlanEventWithoutArguments(
    name: k::Term<SourceIdentifier>,
    expected: k::Term<TypeRef>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Plan> {
    EmitWithoutArguments(
        FindCallName(name, scope),
        expected,
    )
}

#[k::function(partial, internal)]
pub fn EmitWithoutArguments(binding: k::Term<Binding>, expected: k::Term<TypeRef>)
-> k::Term<Plan>;

k::equations! {
    for EmitWithoutArguments;
    emit_without_arguments_resolved_event: (BoundName::Bound(BindingPlace::Event(event, parameters), _, _), expected) =>
        kequal::ite(list::size(parameters) == 0,
            Pending::Emit(event, [], expected), Pending::Error("call-argument-count"));
    #[k::equation(owise)]
    invalid_nullary_emit_target: (binding, _) => InvalidEmit(binding);
}

#[k::function(total, internal)]
pub fn InvalidEmit(binding: k::Term<Binding>) -> k::Term<Plan>;

k::equations! {
    for InvalidEmit;
    unknown_emit_target: (BoundName::Missing()) => Pending::Error("unknown-event");
    missing_emit_namespace: (BoundName::MissingNamespace()) => Pending::Error("unknown-namespace");
    #[k::requires(!IsRuntimeCallee(callee))]
    ordinary_emit_target: (BoundName::Bound(BindingPlace::Function(callee, _), _, _)) => Pending::Error("emit-not-required");
    parameterless_emit_target: (BoundName::Bound(BindingPlace::Callable(Callee::Script(_)), _, _)) => Pending::Error("emit-not-required");
    tuple_constructor_emit: (BoundName::Bound(BindingPlace::Variant(_, Payload::Tuple(_)), _, _)) => Pending::Error("emit-not-required");
    effect_emit_target: (BoundName::Bound(BindingPlace::Effect(_, _), _, _)) => Pending::Error("wrong-call-keyword");
    runtime_emit_target: (BoundName::Bound(BindingPlace::Function(Callee::Host(_), _), _, _)) => Pending::Error("wrong-call-keyword");
    #[k::equation(owise)]
    non_callable_emit_target: (_) => Pending::Error("not-callable");
}
