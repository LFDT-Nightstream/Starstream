//! Validate resolved plans before constructing the shared typed artifact.

use crate::plan::{BindingPlace, Pending, Plan, PublicStorageValue};
use crate::types::{Resolved, Substitution};
use k::builtin::{Bool, Int, string};
use starstream_syntax::{IntegerType, PrimitiveType};
use starstream_typed_ast::integer_bounds::{Minimum, Modulus};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

k::sorts! { PlanValidity; }

#[k::constructors(sort = PlanValidity, result = k::KResult, internal)]
pub enum Validity {
    #[k::syntax("#validCheckedPlan")]
    Ready(),
    #[k::syntax("#invalidCheckedPlan({reason})")]
    Invalid { reason: string::String },
    #[k::syntax("#unsupportedCheckedPlan")]
    Unsupported(),
}

#[k::function(partial, internal)]
pub fn Validate(plan: k::Term<Plan>, types: k::Term<Substitution>) -> k::Term<PlanValidity>;

#[k::function(total, internal)]
pub fn Follow(first: k::Term<PlanValidity>, next: k::Term<PlanValidity>) -> k::Term<PlanValidity>;

#[k::function(partial, internal)]
pub fn ValidateLiteral(value: k::Term<Int>, ty: k::Term<ValueType>) -> k::Term<PlanValidity>;

#[k::function(partial, internal)]
pub fn ValidateNegation(value: k::Term<Plan>, ty: k::Term<ValueType>, types: k::Term<Substitution>) -> k::Term<PlanValidity>;

#[k::function(total, internal)]
pub fn SupportsResult(ty: k::Term<ValueType>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn SupportsScalar(ty: k::Term<ValueType>) -> k::Term<Bool>;

k::equations! {
    for Follow;
    follow_valid_plan: (Validity::Ready(), next) => next;
    earlier_static_error: (Validity::Invalid(reason), _) => Validity::Invalid(reason);
    later_static_error: (Validity::Unsupported(), Validity::Invalid(reason)) => Validity::Invalid(reason);
    after_unsupported_plan: (Validity::Unsupported(), Validity::Ready()) => Validity::Unsupported();
    both_unsupported: (Validity::Unsupported(), Validity::Unsupported()) => Validity::Unsupported();
}

k::equations! {
    for Validate;
    use Pending::*;
    invalid_plan: (Error(reason), _) => Validity::Invalid(reason);
    return_value: (Return(_, value), types) => ValidateCallBoundary(value, types);
    tail_value: (Tail(_, value), types) => ValidateCallBoundary(value, types);
    discarded_tail_value: (UnusedTail(_, value), types) => ValidateCallBoundary(value, types);
    code_after_return: (CheckRemainder(ret, rest), types) =>
        Follow(Validate(ret, types), Validate(rest, types));
    both_branches: (Branch(condition, yes, no), types) =>
        Follow(Validate(condition, types), Follow(Validate(yes, types), Validate(no, types)));
    discarded_value: (Discard(value, rest), types) => Follow(ValidateCallBoundary(value, types), Validate(rest, types));
    #[k::requires(SupportsScalar(Resolved(ty, types)))]
    local_binding: (Binding(_, _, ty, _, value, rest), types) =>
        Follow(ValidateCallBoundary(value, types), Validate(rest, types));
    yield_continuation: (Yield(_, rest), types) => Validate(rest, types);
    storage_assignment: (StorageWrite(_, value, rest), types) =>
        Follow(Validate(value, types), Follow(ValidateDisclosure(PublicStorageValue(value)), Validate(rest, types)));
    local_assignment: (Write(_, value, rest), types) => Follow(ValidateCallBoundary(value, types), Validate(rest, types));
    argument_reference: (Reference(BindingPlace::Argument(_), _, _), _) => Validity::Ready();
    scalar_storage_reference: (Reference(BindingPlace::Storage(_), actual, _), types) =>
        if SupportsScalar(Resolved(actual, types)) { Validity::Ready() } else { Validity::Unsupported() };
    local_reference: (Reference(BindingPlace::Local(_), actual, _), types) =>
        if SupportsScalar(Resolved(actual, types)) { Validity::Ready() } else { Validity::Unsupported() };
    integer_literal: (Number(value, ty), types) => ValidateLiteral(value, Resolved(ty, types));
    boolean_literal: (Boolean(_, _), _) => Validity::Ready();
    unit_literal: (Unit(_), _) => Validity::Ready();
    disclosed_value: (Disclosed(value), types) => Validate(value, types);
    parenthesized: (Group(value), types) => Validate(value, types);
    signed_value: (Negation(ty, value), types) => ValidateNegation(value, Resolved(ty, types), types);
    binary_arithmetic: (Arithmetic(_, _, lhs, rhs), types) =>
        Follow(Validate(lhs, types), Validate(rhs, types));
    binary_equality: (Equality(_, _, lhs, rhs), types) =>
        Follow(Validate(lhs, types), Validate(rhs, types));
    #[k::equation(owise)]
    artifact_form_not_yet_supported: (_, _) => Validity::Unsupported();
}

#[k::equation]
fn literal_in_width(
    value: Int,
    width: IntegerType,
    k::term![ValidateLiteral(value, width)]: k::Term<PlanValidity>,
) -> k::Term<PlanValidity> {
    if value >= Minimum(width) && value < Minimum(width) + Modulus(width) {
        Validity::Ready()
    } else {
        Validity::Invalid("literal-out-of-range")
    }
}

#[k::equation]
fn negation_in_width(
    value: Plan,
    width: IntegerType,
    types: Substitution,
    k::term![ValidateNegation(value, width, types)]: k::Term<PlanValidity>,
) -> k::Term<PlanValidity> {
    ValidateSigned(value, width, Minimum(width) < 0, types)
}

#[k::function(partial, internal)]
pub fn ValidateSigned(
    value: k::Term<Plan>, width: k::Term<IntegerType>,
    signed: k::Term<Bool>, types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateSigned;
    signed_literal: (Pending::Number(value, _), width, true, _) => ValidateLiteral(0 - value, width);
    unsigned_literal: (Pending::Number(_, _), _, false, _) => Validity::Invalid("unsigned-negation");
    #[k::equation(owise)]
    signed_expression: (value, _, signed, types) => Follow(Validate(value, types),
        if signed { Validity::Ready() } else { Validity::Invalid("unsigned-negation") });
}

k::equations! {
    for SupportsResult;
    unit_result: (AggregateType::Unit()) => true;
    #[k::equation(owise)]
    scalar_result: (ty) => SupportsScalar(ty);
}

#[k::equation]
fn known_scalar(
    ty: PrimitiveType,
    k::term![SupportsScalar(ty)]: k::Term<Bool>,
) -> k::Term<Bool> {
    true
}

k::equations! {
    for SupportsScalar;
    #[k::equation(owise)]
    other_type: (_) => false;
}

#[k::function(total, internal)]
pub fn ValidateDisclosure(public: k::Term<Bool>) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateDisclosure;
    public_value: (true) => Validity::Ready();
    private_value: (false) => Validity::Invalid("explicit-disclosure-required");
}

#[k::function(partial, internal)]
pub fn ValidateCallBoundary(value: k::Term<Plan>, types: k::Term<Substitution>) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateCallBoundary;
    direct_call: (Pending::CallValue(_, actual, _, _), types) =>
        if SupportsResult(Resolved(actual, types)) { Validity::Ready() } else { Validity::Unsupported() };
    #[k::equation(owise)]
    ordinary_value: (value, types) => Validate(value, types);
}
