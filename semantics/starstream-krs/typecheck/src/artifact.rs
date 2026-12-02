//! Construct the shared artifact from statically validated plans.

use crate::names::IdentifierText;
use crate::plan::{Binding, BindingPlace, Collect, Destination, Lexical, Pending, Plan, PlanBody};
use crate::types::{Empty, Resolved, Solution, Solved, Substitution, TypeRef};
use crate::validate::{PlanValidity, SupportsResult, Validate, Validity};
use k::builtin::{Int, Map, map, set, string};
use starstream_syntax::{Body, PrimitiveType, SourceIdentifier, Type};
use starstream_typed_ast::{
    Body as TypedBlock, CheckedResult, Expr as TypedExpr, Operation as TypedOperation,
    ResultType, TypedBody, TypedExpression,
};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

#[k::function(partial, internal)]
pub fn AsResult(ty: k::Term<ValueType>) -> k::Term<CheckedResult>;

k::equations! {
    for AsResult;
    unit_result: (AggregateType::Unit()) => ResultType::Unit();
}

#[k::equation]
fn as_scalar_result(
    ty: PrimitiveType,
    k::term![AsResult(ty)]: k::Term<CheckedResult>,
) -> k::Term<CheckedResult> {
    ty
}

#[k::function(partial, internal)]
pub fn AsScalar(ty: k::Term<ValueType>) -> k::Term<PrimitiveType>;

#[k::equation]
fn as_primitive_type(
    ty: PrimitiveType,
    k::term![AsScalar(ty)]: k::Term<PrimitiveType>,
) -> k::Term<PrimitiveType> {
    ty
}

#[k::function(partial, internal)]
pub fn TypedBlockOf(
    plan: k::Term<Plan>,
    types: k::Term<Substitution>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<TypedBody>;

#[k::function(partial, internal)]
pub fn TypedValueOf(
    plan: k::Term<Plan>,
    types: k::Term<Substitution>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<TypedExpression>;

#[k::function(partial, internal)]
pub fn ScalarType(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<PrimitiveType> {
    AsScalar(Resolved(ty, types))
}

// Give each declaration a stable per-function slot in lexical order.
#[k::function(partial, internal)]
pub fn NumberLocals(plan: k::Term<Plan>, locals: k::Term<Map<Int, Int>>) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberLocals;
    number_tail_value: (Pending::Tail(_, value), locals) => NumberCallValue(value, locals);
    number_return_value: (Pending::Return(_, value), locals) => NumberCallValue(value, locals);
    number_unused_value: (Pending::UnusedTail(_, value), locals) => NumberCallValue(value, locals);
    number_reachable_return: (Pending::CheckRemainder(ret, _), locals) => NumberLocals(ret, locals);
    number_binding: (Pending::Binding(_, slot, _, _, value, next), locals) =>
        NumberLocals(next, NumberCallValue(value, map::update(locals, slot, map::size(locals))));
    number_after_assignment: (Pending::Write(_, value, next), locals) => NumberLocals(next, NumberCallValue(value, locals));
    number_after_yield: (Pending::Yield(_, next), locals) => NumberLocals(next, locals);
    number_after_storage_write: (Pending::StorageWrite(_, _, next), locals) => NumberLocals(next, locals);
    number_after_discard: (Pending::Discard(value, next), locals) => NumberLocals(next, NumberCallValue(value, locals));
    number_branches: (Pending::Branch(_, yes, no), locals) =>
        NumberLocals(no, NumberLocals(yes, locals));
    #[k::equation(owise)]
    no_declaration: (_, locals) => locals;
}

k::equations! {
    for TypedBlockOf;
    binding: (Pending::Binding(name, slot, ty, mutable, value, next), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Let(IdentifierText(name), map::get(locals, slot),
            ScalarType(ty, types), mutable, TypedValueOf(value, types, locals), TypedBlockOf(next, types, locals)));
    assignment: (Pending::Write(slot, value, next), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Assign(map::get(locals, slot), TypedValueOf(value, types, locals), TypedBlockOf(next, types, locals)));
    yield_continuation: (Pending::Yield(abis, next), types, locals) =>
        TypedBlock::Yield(abis, TypedBlockOf(next, types, locals));
    storage_assignment: (Pending::StorageWrite(field, value, next), types, locals) =>
        TypedBlock::StorageWrite(field, TypedValueOf(value, types, locals), TypedBlockOf(next, types, locals));
    statement_expression: (Pending::Discard(value, next), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Discard(TypedValueOf(value, types, locals), TypedBlockOf(next, types, locals)));
    discarded_unit_tail: (Pending::UnusedTail(_, Pending::Unit(_)), _, _) =>
        TypedBlock::Tail(TypedExpr::Unit());
    #[k::equation(owise)]
    discarded_value_tail: (Pending::UnusedTail(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Discard(TypedValueOf(value, types, locals), TypedBlock::Tail(TypedExpr::Unit())));
    reachable_return: (Pending::CheckRemainder(ret, _), types, locals) =>
        TypedBlockOf(ret, types, locals);
    tail: (Pending::Tail(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Tail(TypedValueOf(value, types, locals)));
    explicit_return: (Pending::Return(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Return(TypedValueOf(value, types, locals)));
    conditional: (Pending::Branch(condition, yes, no), types, locals) =>
        TypedBlock::If(TypedValueOf(condition, types, locals), TypedBlockOf(yes, types, locals), TypedBlockOf(no, types, locals));
}

k::equations! {
    for TypedValueOf;
    returned_call_value: (Pending::CallValue(_, ty, _, site), types, locals) =>
        CallResultValue(Resolved(ty, types), map::get(locals, site));
    unit: (Pending::Unit(_), _, _) => TypedExpr::Unit();
    local: (Pending::Reference(BindingPlace::Local(slot), ty, _), types, locals) =>
        TypedExpr::Local(map::get(locals, slot), ScalarType(ty, types));
    argument: (Pending::Reference(BindingPlace::Argument(slot), ty, _), types, _) =>
        TypedExpr::Argument(slot, ScalarType(ty, types));
    storage: (Pending::Reference(BindingPlace::Storage(field), ty, _), types, _) =>
        TypedExpr::StorageRead(field, ScalarType(ty, types));
    integer: (Pending::Number(value, ty), types, _) => TypedExpr::Integer(value, ScalarType(ty, types));
    signed_literal: (Pending::Negation(ty, Pending::Number(value, _)), types, _) =>
        TypedExpr::Integer(0 - value, ScalarType(ty, types));
    #[k::equation(owise)]
    unary_minus: (Pending::Negation(ty, value), types, locals) =>
        TypedExpr::Negate(ScalarType(ty, types), TypedValueOf(value, types, locals));
    boolean: (Pending::Boolean(value, _), _, _) => TypedExpr::Boolean(value);
    disclosure: (Pending::Disclosed(value), types, locals) =>
        TypedExpr::Disclose(TypedValueOf(value, types, locals));
    grouping: (Pending::Group(value), types, locals) => TypedValueOf(value, types, locals);
    arithmetic: (Pending::Arithmetic(op, ty, lhs, rhs), types, locals) =>
        TypedExpr::Binary(op, ScalarType(ty, types), TypedValueOf(lhs, types, locals), TypedValueOf(rhs, types, locals));
    equality: (Pending::Equality(_, _, lhs, rhs), types, locals) =>
        TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(), TypedValueOf(lhs, types, locals), TypedValueOf(rhs, types, locals));
}

k::sorts! { CheckedBody; }

#[k::constructors(sort = CheckedBody, result = k::KResult, internal)]
pub enum BodyCheck {
    #[k::syntax("#readyTypedBody({result}, {body})")]
    Ready { result: CheckedResult, body: TypedBody },
    #[k::syntax("#rejectedTypedBody({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedTypedBody({reason})")]
    Unsupported { reason: string::String },
}

#[k::function(partial, internal)]
pub fn CheckBody(
    body: k::Term<Body>, result: k::Term<ValueType>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<CheckedBody>;

#[k::function(partial, internal)]
pub fn SolveBody(result: k::Term<ValueType>, plan: k::Term<Plan>) -> k::Term<CheckedBody> {
    SealBody(result, plan, Collect(plan, Empty()))
}

#[k::function(partial, internal)]
pub fn SealBody(
    result: k::Term<ValueType>, plan: k::Term<Plan>, solution: k::Term<Solution>,
) -> k::Term<CheckedBody>;

#[k::function(partial, internal)]
pub fn PublishBody(
    result: k::Term<ValueType>, plan: k::Term<Plan>, types: k::Term<Substitution>,
    validity: k::Term<PlanValidity>,
) -> k::Term<CheckedBody>;

k::equations! {
    for CheckBody;
    #[k::requires(SupportsResult(result))]
    supported_result: (body, result, bindings) =>
        SolveBody(result, PlanBody(body, Destination::Returns(result), Lexical::Scope(bindings, set::empty()), 1));
    #[k::requires(!SupportsResult(result))]
    unsupported_result: (_, result, _) => BodyCheck::Unsupported("return-type");
}

k::equations! {
    for SealBody;
    constraint_rejection: (_, _, Solved::Error(reason)) => BodyCheck::Rejected(reason);
    validate_resolved_plan: (result, plan, Solved::Yes(types)) =>
        PublishBody(result, plan, types, Validate(plan, types));
}

k::equations! {
    for PublishBody;
    publish_valid_body: (result, plan, types, Validity::Ready()) =>
        BodyCheck::Ready(AsResult(result), TypedBlockOf(plan, types, NumberLocals(plan, map::empty())));
    reject_invalid_body: (_, _, _, Validity::Invalid(reason)) => BodyCheck::Rejected(reason);
    missing_artifact_form: (_, _, _, Validity::Unsupported()) => BodyCheck::Unsupported("body-form");
}

#[k::function(total, internal)]
pub fn NumberCallValue(value: k::Term<Plan>, locals: k::Term<Map<Int, Int>>) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberCallValue;
    call_result_slot: (Pending::CallValue(_, _, _, site), locals) =>
        map::update(locals, site, map::size(locals));
    #[k::equation(owise)]
    ordinary_value_slot: (_, locals) => locals;
}

#[k::function(partial, internal)]
pub fn BeforeCallValue(
    value: k::Term<Plan>, types: k::Term<Substitution>, locals: k::Term<Map<Int, Int>>,
    next: k::Term<TypedBody>,
) -> k::Term<TypedBody>;

k::equations! {
    for BeforeCallValue;
    call_before_use: (Pending::CallValue(callee, ty, _, site), types, locals, next) =>
        TypedBlock::Call(callee, [], AsResult(Resolved(ty, types)), map::get(locals, site), next);
    #[k::equation(owise)]
    ordinary_value: (_, _, _, next) => next;
}

#[k::function(partial, internal)]
pub fn CallResultValue(ty: k::Term<ValueType>, slot: k::Term<Int>) -> k::Term<TypedExpression>;

k::equations! {
    for CallResultValue;
    call_returned_unit: (AggregateType::Unit(), _) => TypedExpr::Unit();
}

#[k::equation]
fn call_returned_scalar(
    ty: PrimitiveType,
    slot: Int,
    k::term![CallResultValue(ty, slot)]: k::Term<TypedExpression>,
) -> k::Term<TypedExpression> {
    TypedExpr::Local(slot, ty)
}
