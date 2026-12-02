//! Resolve lexical bindings and collect constraints without referring to runtime instructions.

use crate::annotations::Annotated;
use crate::control::{
    ArmPlan, BlockResult, CheckArmResults, CheckFallback, CollectArms, FirstArmResult,
    PlanArms, PlanConditional, PlanLetElse,
};
use crate::product::{CollectProducts, PlanProduct, PlanProductBinding, ProductPlan};
use crate::types::{
    Equate, Expected, RequireComparable, RequireInteger, Solution, Solved, TypeRef,
};
use k::builtin::{Bool, Int, List, Map, Set, kequal, map, set, string};
use starstream_syntax::{
    Block, Body, Expr, GroupedExpr, Grouping, NegativeZero, RadixInteger, RadixTokenText, ReadRadix,
    SourceExpr, SourceIdentifier, TupleExpr, UnitExpr, UnitSyntax,
};
use starstream_typed_ast::{Operation, TypedOperator};
use starstream_typed_ast::call::{CallTarget, Callee};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_syntax::Type;

k::sorts! {
    Binding;
    Scope;
    BodyDestination;
    Plan;
    Place;
}

#[k::constructors(sort = Place, result = k::KResult, internal)]
pub enum BindingPlace {
    #[k::syntax("#callablePlace({callee})")]
    Callable { callee: CallTarget },
    #[k::syntax("#parameterPlace({slot})")]
    Argument { slot: Int },
    #[k::syntax("#localPlace({slot})")]
    Local { slot: Int },
    #[k::syntax("#storagePlace({name})")]
    Storage { name: string::String },
    #[k::syntax("#memberPlace({parent}, {index})")]
    Element { parent: Place, index: Int },
}

#[k::constructors(sort = Binding, result = k::KResult, internal)]
pub enum BoundName {
    #[k::syntax("#bound({place}, {ty}, {mutable})")]
    Bound {
        place: Place,
        ty: TypeRef,
        mutable: Bool,
    },
}

#[k::constructors(sort = Scope, result = k::KResult, internal)]
pub enum Lexical {
    #[k::syntax("#scope({visible}, {declared})")]
    Scope {
        visible: Map<SourceIdentifier, Binding>,
        declared: Set<SourceIdentifier>,
    },
}

#[k::constructors(sort = BodyDestination, result = k::KResult, internal)]
pub enum Destination {
    #[k::syntax("#tailReturns({ty})")]
    Returns { ty: ValueType },
    #[k::syntax("#tailDiscarded({ty})")]
    Discards { ty: ValueType },
}

#[k::function(total, internal)]
pub fn FunctionType(destination: k::Term<BodyDestination>) -> k::Term<ValueType>;

k::equations! {
    for FunctionType;
    function_tail_type: (Destination::Returns(ty)) => ty;
    enclosing_return_type: (Destination::Discards(ty)) => ty;
}

#[k::constructors(sort = Plan, result = k::KResult, internal)]
pub enum Pending {
    #[k::syntax("#plannedCallValue({callee}, {actual}, {expected}, {site})")]
    CallValue { callee: CallTarget, actual: TypeRef, expected: TypeRef, site: Int },
    #[k::syntax("#planYield({abis}, {next})")]
    Yield { abis: List<string::String>, next: Plan },
    #[k::syntax("#planUnsupported")]
    Unsupported(),
    #[k::syntax("#planError({reason})")]
    Error { reason: string::String },
    #[k::syntax("#planReturn({ty}, {value})")]
    Return { ty: ValueType, value: Plan },
    #[k::syntax("#planTail({ty}, {value})")]
    Tail { ty: ValueType, value: Plan },
    #[k::syntax("#planUnusedTail({ty}, {value})")]
    UnusedTail { ty: TypeRef, value: Plan },
    #[k::syntax("#planCheckRemainder({ret}, {rest})")]
    CheckRemainder { ret: Plan, rest: Plan },
    #[k::syntax("#planBranch({condition}, {yes}, {no})")]
    Branch {
        condition: Plan,
        yes: Plan,
        no: Plan,
    },
    #[k::syntax("#planMatch({slot}, {ty}, {subject}, {arms})")]
    Match {
        slot: Int,
        ty: TypeRef,
        subject: Plan,
        arms: ArmPlan,
    },
    #[k::syntax("#planLetElse({value}, {pattern}, {next}, {fallback})")]
    LetElse {
        value: Plan,
        pattern: Plan,
        next: Plan,
        fallback: Plan,
    },
    #[k::syntax("#planDiscard({value}, {next})")]
    Discard { value: Plan, next: Plan },
    #[k::syntax("#planBinding({name}, {slot}, {ty}, {mutable}, {value}, {next})")]
    Binding {
        name: SourceIdentifier,
        slot: Int,
        ty: TypeRef,
        mutable: Bool,
        value: Plan,
        next: Plan,
    },
    #[k::syntax("#planStorageWrite({field}, {value}, {next})")]
    StorageWrite {
        field: string::String,
        value: Plan,
        next: Plan,
    },
    #[k::syntax("#planWrite({slot}, {value}, {next})")]
    Write { slot: Int, value: Plan, next: Plan },
    #[k::syntax("#planReference({place}, {actual}, {expected})")]
    Reference {
        place: Place,
        actual: TypeRef,
        expected: TypeRef,
    },
    #[k::syntax("#planNumber({value}, {ty})")]
    Number { value: Int, ty: TypeRef },
    #[k::syntax("#planBool({value}, {ty})")]
    Boolean { value: Bool, ty: TypeRef },
    #[k::syntax("#planUnit({ty})")]
    Unit { ty: TypeRef },
    #[k::syntax("#planTuple({members}, {ty})")]
    Tuple { members: ProductPlan, ty: TypeRef },
    #[k::syntax("#checkBindingType({actual}, {expected}, {next})")]
    CheckBindingType {
        actual: TypeRef,
        expected: TypeRef,
        next: Plan,
    },
    #[k::syntax("#planDisclosed({value})")]
    Disclosed { value: Plan },
    #[k::syntax("#planGroup({value})")]
    Group { value: Plan },
    #[k::syntax("#planNegate({ty}, {value})")]
    Negation { ty: TypeRef, value: Plan },
    #[k::syntax("#planArithmetic({operator}, {ty}, {left}, {right})")]
    Arithmetic {
        operator: TypedOperator,
        ty: TypeRef,
        left: Plan,
        right: Plan,
    },
    #[k::syntax("#planEquality({ty}, {operand_type}, {left}, {right})")]
    Equality {
        ty: TypeRef,
        operand_type: TypeRef,
        left: Plan,
        right: Plan,
    },
}

// Each syntax node gets a distinct supply, including nodes in sibling
// scopes. A local declaration can use its own supply for its slot and type.
#[k::function(total, internal)]
pub fn Child(parent: k::Term<Int>, offset: k::Term<Int>) -> k::Term<Int> {
    4 * parent + offset
}

#[k::function(partial, internal)]
pub fn PlanBody(
    body: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn Declare(
    binding: k::Term<SourceIdentifier>,
    ty: k::Term<TypeRef>,
    mutable: k::Term<Bool>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn Assign(
    binding: k::Term<Binding>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanValue(
    expr: k::Term<SourceExpr>,
    ty: k::Term<TypeRef>,
    visible: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanIntegerPair(
    op: k::Term<TypedOperator>,
    left: k::Term<SourceExpr>,
    right: k::Term<SourceExpr>,
    ty: k::Term<TypeRef>,
    scope: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    Pending::Arithmetic(
        op,
        ty,
        PlanValue(left, ty, scope, Child(id, 1)),
        PlanValue(right, ty, scope, Child(id, 2)),
    )
}

#[k::function(total, internal)]
pub fn Read(binding: k::Term<Binding>, ty: k::Term<TypeRef>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanGroup(
    expression: k::Term<GroupedExpr>,
    ty: k::Term<TypeRef>,
    visible: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanDecimal(value: k::Term<Int>, ty: k::Term<TypeRef>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanRadix(text: k::Term<string::String>, ty: k::Term<TypeRef>) -> k::Term<Plan>;

k::equations! {
    for PlanBody;
    use Block::*;
    use Lexical::Scope;
    let_local: (Let(name, value, next), ty, scope, id) =>
        Declare(name, Expected::Inferred(id), false, value, next, ty, scope, id);
    let_mutable_local: (LetMutable(name, value, next), ty, scope, id) =>
        Declare(name, Expected::Inferred(id), true, value, next, ty, scope, id);
    let_typed_local: (LetTyped(name, annotation, value, next), ty, scope, id) =>
        Declare(name, Expected::Fixed(Annotated(annotation)), false, value, next, ty, scope, id);
    let_mutable_typed_local: (LetMutableTyped(name, annotation, value, next), ty, scope, id) =>
        Declare(name, Expected::Fixed(Annotated(annotation)), true, value, next, ty, scope, id);
    let_product: (LetProduct(pattern, value, next), destination, scope, id) =>
        PlanProductBinding(pattern, false, value, next, destination, scope, id);
    let_mutable_product: (LetMutableProduct(pattern, value, next), destination, scope, id) =>
        PlanProductBinding(pattern, true, value, next, destination, scope, id);
    inferred_let_else: (LetElse(pattern, value, fallback, next), ty, scope, id) =>
        PlanLetElse(pattern, Expected::Inferred(id), value, fallback, next, ty, scope, id);
    annotated_let_else: (LetElseTyped(pattern, annotation, value, fallback, next), ty, scope, id) =>
        PlanLetElse(pattern, Expected::Fixed(Annotated(annotation)), value, fallback, next, ty, scope, id);
    #[k::requires(map::in_keys(name, visible))]
    reassign_local: (Assignment(name, value, next), ty, Scope(visible, declared), id) =>
        Assign(map::get(visible, name), value, next, ty, Scope(visible, declared), id);
    #[k::requires(!map::in_keys(name, visible))]
    unknown_target: (Assignment(name, _, _), _, Scope(visible, _), _) =>
        Pending::Error("unbound-name");
    assignment_last: (AssignLast(name, value), ty, scope, id) =>
        PlanBody(Assignment(name, value, UnitSyntax::Unit()), ty, scope, id);
    yield_outside_constructor: (BareYield(), _, _, _) => Pending::Error("yield-outside-constructor");
    yield_then_outside_constructor: (BareYieldThen(_), _, _, _) => Pending::Error("yield-outside-constructor");
    abi_yield_outside_constructor: (AbiYield(_), _, _, _) => Pending::Error("yield-outside-constructor");
    abi_yield_then_outside_constructor: (AbiYieldThen(_, _), _, _, _) => Pending::Error("yield-outside-constructor");
    resume_outside_method: (Resume(), _, _, _) => Pending::Error("resume-outside-method");
    discard_expression: (Discard(value, next), ty, Scope(visible, declared), id) =>
        Pending::Discard(PlanValue(value, Expected::Inferred(id), visible, Child(id, 1)),
            PlanBody(next, ty, Scope(visible, declared), Child(id, 2)));
    discard_last_expression: (DiscardLast(value), destination, scope, id) =>
        PlanBody(Discard(value, UnitSyntax::Unit()), destination, scope, id);
    explicit_return: (Return(value), destination, Scope(visible, _), id) =>
        PlanReturn(value, FunctionType(destination), visible, id);
    explicit_unit_return: (ReturnUnit(), destination, _, _) =>
        PlanUnitReturn(FunctionType(destination));
    returning_statement: (ReturnThen(value, rest), destination, Scope(visible, declared), id) =>
        Pending::CheckRemainder(PlanReturn(value, FunctionType(destination), visible, Child(id, 1)),
            PlanBody(rest, destination, Scope(visible, declared), Child(id, 2)));
    returning_unit_statement: (ReturnUnitThen(rest), destination, scope, id) =>
        Pending::CheckRemainder(PlanUnitReturn(FunctionType(destination)),
            PlanBody(rest, destination, scope, Child(id, 1)));
    nested_block: (Nested(body), ty, Scope(visible, _), id) =>
        PlanBody(body, ty, Scope(visible, set::empty()), Child(id, 1));
    conditional_body: (Conditional(condition, yes, rest), ty, Scope(visible, _), id) =>
        PlanConditional(condition, yes, rest, ty, visible, id);
    match_body: (Match(subject, arms), ty, Scope(visible, _), id) =>
        Pending::Match(id, Expected::Inferred(id),
            PlanValue(subject, Expected::Inferred(id), visible, Child(id, 1)),
            PlanArms(arms, id, Expected::Inferred(id), ty, visible, Child(id, 2)));
}

#[k::function(partial, internal)]
pub fn PlanReturn(
    value: k::Term<SourceExpr>,
    ty: k::Term<ValueType>,
    visible: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    Pending::Return(ty, PlanValue(value, Expected::Fixed(ty), visible, id))
}

#[k::function(total, internal)]
pub fn PlanUnitReturn(ty: k::Term<ValueType>) -> k::Term<Plan> {
    Pending::Return(ty, Pending::Unit(Expected::Fixed(ty)))
}

#[k::equation]
fn plan_tail(
    value: SourceExpr,
    ty: ValueType,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        value,
        Destination::Returns(ty),
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Tail(ty, PlanValue(value, Expected::Fixed(ty), visible, id))
}

#[k::equation]
fn plan_discarded_tail(
    value: SourceExpr,
    visible: Map,
    id: Int,
    k::term![PlanBody(
        value,
        Destination::Discards(_),
        Lexical::Scope(visible, _),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::UnusedTail(
        Expected::Inferred(id),
        PlanValue(value, Expected::Inferred(id), visible, Child(id, 1)),
    )
}

k::equations! {
    for Declare;
    use Lexical::Scope;
    #[k::requires(set::contains(name, declared))]
    duplicate_local: (name, _, _, _, _, _, Scope(_, declared), _) => Pending::Error("duplicate-local");
    #[k::requires(!set::contains(name, declared))]
    bind_local: (name, ty, mutable, value, next, result, Scope(visible, declared), id) =>
        Pending::Binding(name, id, ty, mutable, PlanValue(value, ty, visible, Child(id, 1)),
            PlanBody(next, result,
                Scope(map::update(visible, name, BoundName::Bound(BindingPlace::Local(id), ty, mutable)),
                    set::union(declared, set::item(name))), Child(id, 2)));
}

k::equations! {
    for Assign;
    use BoundName::Bound;
    reject_immutable_target: (Bound(_, _, false), _, _, _, _, _) =>
        Pending::Error("immutable-assignment");
    change_storage: (Bound(BindingPlace::Storage(field), ty, true), value, next, result,
        Lexical::Scope(visible, declared), id) =>
        Pending::StorageWrite(field, PlanValue(value, ty, visible, Child(id, 1)),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)));
    change_local: (Bound(BindingPlace::Local(slot), ty, true), value, next, result,
        Lexical::Scope(visible, declared), id) =>
        Pending::Write(slot, PlanValue(value, ty, visible, Child(id, 1)),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)));
}

k::equations! {
    for PlanValue;
    use Expr::*;
    #[k::requires(map::in_keys(name, scope))]
    runtime_call: (RuntimeCall(name), ty, scope, id) => PlanRuntimeCall(map::get(scope, name), ty, id);
    #[k::requires(!map::in_keys(name, scope))]
    unknown_runtime_call: (RuntimeCall(name), _, scope, _) => Pending::Error("unbound-name");
    #[k::requires(map::in_keys(name, scope))]
    script_call: (CallNoArguments(name), ty, scope, id) => PlanScriptCall(map::get(scope, name), ty, id);
    #[k::requires(!map::in_keys(name, scope))]
    unknown_script_call: (CallNoArguments(name), _, scope, _) => Pending::Error("unbound-name");
    explicit_disclosure: (Disclose(value), ty, scope, id) =>
        Pending::Disclosed(PlanValue(value, ty, scope, Child(id, 1)));
    equality: (Equal(lhs, rhs), ty, scope, id) =>
        Pending::Equality(ty, Expected::Inferred(id),
            PlanValue(lhs, Expected::Inferred(id), scope, Child(id, 1)),
            PlanValue(rhs, Expected::Inferred(id), scope, Child(id, 2)));
    sum: (Add(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Add(), lhs, rhs, ty, scope, id);
    difference: (Subtract(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Subtract(), lhs, rhs, ty, scope, id);
    product: (Multiply(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Multiply(), lhs, rhs, ty, scope, id);
    division: (Divide(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Divide(), lhs, rhs, ty, scope, id);
    remainder: (Remainder(lhs, rhs), ty, scope, id) => PlanIntegerPair(Operation::Remainder(), lhs, rhs, ty, scope, id);
    negation: (Negate(value), ty, scope, id) =>
        Pending::Negation(ty, PlanValue(value, ty, scope, Child(id, 1)));
}

#[k::equation]
fn plan_group(
    group: GroupedExpr,
    ty: TypeRef,
    scope: Map,
    id: Int,
    k::term![PlanValue(group, ty, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanGroup(group, ty, scope, id)
}

k::equations! {
    for PlanGroup;
    grouped_expression: (Grouping::Parentheses(value), ty, scope, id) =>
        Pending::Group(PlanValue(value, ty, scope, Child(id, 1)));
}

#[k::equation]
fn plan_number(
    value: Int,
    ty: TypeRef,
    k::term![PlanValue(value, ty, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanDecimal(value, ty)
}

#[k::equation]
fn plan_negative_zero(
    token: NegativeZero,
    ty: TypeRef,
    k::term![PlanValue(token, ty, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Negation(ty, Pending::Number(0, ty))
}

#[k::equation]
fn plan_radix_number(
    value: RadixInteger,
    ty: TypeRef,
    k::term![PlanValue(value, ty, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanRadix(RadixTokenText(value), ty)
}

k::equations! {
    for PlanRadix;
    #[k::requires(string::eq(string::substr(text, 0, 1), "-"))]
    signed_radix: (text, ty) => Pending::Negation(ty,
        Pending::Number(ReadRadix(string::substr(text, 1, string::length(text))), ty));
    #[k::requires(string::ne(string::substr(text, 0, 1), "-"))]
    nonnegative_radix: (text, ty) => Pending::Number(ReadRadix(text), ty);
}

k::equations! {
    for PlanDecimal;
    #[k::requires(value < 0)]
    signed_decimal: (value, ty) => Pending::Negation(ty, Pending::Number(0 - value, ty));
    #[k::requires(value >= 0)]
    nonnegative_decimal: (value, ty) => Pending::Number(value, ty);
}

#[k::equation]
fn plan_boolean(
    value: Bool,
    ty: TypeRef,
    k::term![PlanValue(value, ty, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Boolean(value, ty)
}

#[k::equation]
fn plan_unit(
    unit: UnitExpr,
    ty: TypeRef,
    k::term![PlanValue(unit, ty, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Unit(ty)
}

#[k::equation]
fn plan_tuple(
    tuple: TupleExpr,
    ty: TypeRef,
    visible: Map,
    id: Int,
    k::term![PlanValue(tuple, ty, visible, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanProduct(tuple, ty, visible, id)
}

#[k::equation]
#[k::requires(map::in_keys(name, scope))]
fn plan_read(
    name: SourceIdentifier,
    ty: TypeRef,
    scope: Map,
    k::term![PlanValue(name, ty, scope, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Read(map::get(scope, name), ty)
}

#[k::equation]
#[k::requires(!map::in_keys(name, scope))]
fn unknown_name(
    name: SourceIdentifier,
    scope: Map,
    k::term![PlanValue(name, _, scope, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Error("unbound-name")
}

k::equations! {
    for Read;
    callable_without_call: (BoundName::Bound(BindingPlace::Callable(_), _, _), _) =>
        Pending::Unsupported();
    #[k::equation(owise)]
    resolve_name: (BoundName::Bound(place, actual, _), expected) => Pending::Reference(place, actual, expected);
}

#[k::function(partial, internal)]
pub fn Collect(plan: k::Term<Plan>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(total, internal)]
pub fn WithError(solution: k::Term<Solution>, reason: k::Term<string::String>)
-> k::Term<Solution>;

#[k::function(total, internal)]
pub fn CheckCondition(before: k::Term<Solution>, after: k::Term<Solution>) -> k::Term<Solution>;

k::equations! {
    for Collect;
    use Pending::*;
    plan_error: (Error(reason), solution) => WithError(solution, reason);
    unsupported_plan: (Unsupported(), solution) => solution;
    yield_continuation: (Yield(_, next), solution) => Collect(next, solution);
    return_type: (Return(_, value), solution) => Collect(value, solution);
    tail_type: (Tail(_, value), solution) => Collect(value, solution);
    discarded_tail_type: (UnusedTail(_, value), solution) => Collect(value, solution);
    check_unreachable_source: (CheckRemainder(ret, rest), solution) => Collect(rest, Collect(ret, solution));
    branch_types: (Branch(condition, yes, no), solution) =>
        Equate(BlockResult(yes), BlockResult(no),
            Collect(no, Collect(yes, CheckCondition(solution, Collect(condition, solution)))));
    match_types: (Match(_, _, subject, arms), solution) =>
        CheckArmResults(arms, FirstArmResult(arms),
            CollectArms(arms, Collect(subject, solution)));
    let_else_types: (LetElse(value, pattern, next, fallback), solution) =>
        Collect(next, CheckFallback(fallback, Collect(pattern, Collect(value, solution))));
    discard_type: (Discard(value, next), solution) => Collect(next, Collect(value, solution));
    scalar_binding_type: (Binding(_, _, _, _, value, next), solution) => Collect(next, Collect(value, solution));
    storage_write_type: (StorageWrite(_, value, next), solution) => Collect(next, Collect(value, solution));
    initialization_type: (Write(_, value, next), solution) => Collect(next, Collect(value, solution));
    call_value_type: (CallValue(_, actual, expected, _), solution) => Equate(actual, expected, solution);
    reference_type: (Reference(_, actual, expected), solution) => Equate(actual, expected, solution);
    literal_type: (Number(_, ty), solution) => RequireInteger(ty, solution);
    boolean_type: (Boolean(_, ty), solution) => Equate(ty, Expected::Fixed(Type::Bool()), solution);
    unit_type: (Unit(ty), solution) => Equate(ty, Expected::Fixed(AggregateType::Unit()), solution);
    tuple_type: (Tuple(members, ty), solution) => CollectProducts(members, ty, solution);
    pattern_shape_check: (CheckBindingType(actual, expected, next), solution) =>
        Collect(next, Equate(actual, expected, solution));
    disclosed_type: (Disclosed(value), solution) => Collect(value, solution);
    group_type: (Group(value), solution) => Collect(value, solution);
    negation_type: (Negation(ty, value), solution) => RequireInteger(ty, Collect(value, solution));
    arithmetic_types: (Arithmetic(_, ty, left, right), solution) =>
        RequireInteger(ty, Collect(right, Collect(left, solution)));
    equality_types: (Equality(ty, operand_type, left, right), solution) =>
        Equate(ty, Expected::Fixed(Type::Bool()),
            RequireComparable(operand_type, Collect(right, Collect(left, solution))));
}

k::equations! {
    for WithError;
    earlier_error: (Solved::Error(reason), _) => Solved::Error(reason);
    first_error: (Solved::Yes(_), reason) => Solved::Error(reason);
}

k::equations! {
    for CheckCondition;
    earlier_condition_error: (Solved::Error(reason), _) => Solved::Error(reason);
    failed_condition: (Solved::Yes(_), Solved::Error(reason)) =>
        Solved::Error(kequal::ite(string::eq(reason, "type-mismatch"), "condition-not-bool", reason));
    valid_condition: (Solved::Yes(_), Solved::Yes(types)) => Solved::Yes(types);
}

#[k::function(total, internal)]
pub fn PublicStorageValue(value: k::Term<Plan>) -> k::Term<Bool>;

k::equations! {
    for PublicStorageValue;
    use Pending::*;
    explicit: (Disclosed(_)) => true;
    named_parameter: (Reference(BindingPlace::Argument(_), _, _)) => false;
    named_local: (Reference(BindingPlace::Local(_), _, _)) => false;
    grouped: (Group(value)) => PublicStorageValue(value);
    negated: (Negation(_, value)) => PublicStorageValue(value);
    arithmetic_publicity: (Arithmetic(_, _, lhs, rhs)) => PublicStorageValue(lhs) && PublicStorageValue(rhs);
    equality_publicity: (Equality(_, _, lhs, rhs)) => PublicStorageValue(lhs) && PublicStorageValue(rhs);
    #[k::equation(owise)]
    public_leaf: (_) => true;
}

#[k::function(total, internal)]
pub fn PlanRuntimeCall(binding: k::Term<Binding>, expected: k::Term<TypeRef>, site: k::Term<Int>) -> k::Term<Plan>;

k::equations! {
    for PlanRuntimeCall;
    imported_runtime_function: (BoundName::Bound(BindingPlace::Callable(Callee::Host(function)), actual, _), expected, site) =>
        Pending::CallValue(Callee::Host(function), actual, expected, site);
    #[k::equation(owise)]
    invalid_runtime_target: (_, _, _) => Pending::Unsupported();
}

#[k::function(total, internal)]
pub fn PlanScriptCall(binding: k::Term<Binding>, expected: k::Term<TypeRef>, site: k::Term<Int>) -> k::Term<Plan>;

k::equations! {
    for PlanScriptCall;
    direct_script: (BoundName::Bound(BindingPlace::Callable(Callee::Script(name)), actual, _), expected, site) =>
        Pending::CallValue(Callee::Script(name), actual, expected, site);
    #[k::equation(owise)]
    unsupported_script_target: (_, _, _) => Pending::Unsupported();
}
