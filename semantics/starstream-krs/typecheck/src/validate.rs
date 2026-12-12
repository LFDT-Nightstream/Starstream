//! Validate resolved plans before constructing the shared typed artifact.

use crate::control::{ArmPlan, PlannedArm};
use crate::effects::ValidateHandlers;
use crate::invoke::{MethodReceiver, ResolveDeferredMethod};
use crate::plan::{BindingPlace, CheckedFunctionSignature, Pending, Plan};
use crate::product::{PlannedMembers, ProductPlan, ProductTest};
use crate::product_coverage::{
    Coverage, ProductCoverage, ProductRegion, Region, SubtractProductTests,
};
use crate::record_coverage::{CanCheckEnumRecordCoverage, SolvedCoverageSubject};
use crate::types::{
    AttributeProblem, CheckProblem, Expected, Resolved, Substitution, TypeRef, Types, Walk,
};
use k::builtin::{Bool, Int, List, Set, kequal, list, map, set};
use starstream_syntax::{IntegerType, PrimitiveType, Type};
use starstream_typed_ast::aggregate::{
    EnumVariant, Field, Payload, RecordField, Variant, VariantPayload,
};
use starstream_typed_ast::call::SourceOrigin;
use starstream_typed_ast::integer_bounds::{Minimum, Modulus};
use starstream_typed_ast::value_type::{AggregateType, Members, Signature, ValueType, ValueTypes};

k::sorts! { PlanValidity; CompoundValueMode; }

#[k::constructors(sort = CompoundValueMode, result = k::KResult)]
enum CompoundValue {
    #[k::syntax("#storedData")]
    Stored(),
    #[k::syntax("#immutableLocalAggregate")]
    ImmutableLocal(),
    #[k::syntax("#closedDataEnums")]
    Closed(),
}

#[k::constructors(sort = PlanValidity, result = k::KResult, internal)]
pub enum Validity {
    #[k::syntax("#validCheckedPlan")]
    Ready(),
    #[k::syntax("#invalidCheckedPlan({reason})")]
    Invalid { reason: CheckProblem },
    #[k::syntax("#unsupportedCheckedPlan")]
    Unsupported(),
    #[k::syntax("#checkedPlanNeedsHandlerCapture")]
    CaptureRequired(),
    #[k::syntax("#checkedPlanNeedsLexicalCarrier")]
    LexicalCarrierRequired(),
    #[k::syntax("#checkedPlanNeedsEnumRecordCoverage")]
    EnumRecordCoverageRequired(),
}

#[k::function(partial, internal)]
pub fn Validate(plan: k::Term<Plan>, types: k::Term<Substitution>) -> k::Term<PlanValidity>;

#[k::function(total, internal)]
pub fn Follow(first: k::Term<PlanValidity>, next: k::Term<PlanValidity>) -> k::Term<PlanValidity>;

#[k::function(partial, internal)]
pub fn ValidateLiteral(value: k::Term<Int>, ty: k::Term<ValueType>) -> k::Term<PlanValidity>;

#[k::function(partial, internal)]
pub fn ValidateNegation(
    value: k::Term<Plan>,
    ty: k::Term<ValueType>,
    types: k::Term<Substitution>,
    origin: k::Term<SourceOrigin>,
) -> k::Term<PlanValidity>;

#[k::function(total, internal)]
pub fn SupportsResult(ty: k::Term<ValueType>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn SupportsScalar(ty: k::Term<ValueType>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn SupportsLocal(ty: k::Term<ValueType>) -> k::Term<Bool> {
    SupportsActivationValue(ty, CompoundValue::ImmutableLocal())
}

#[k::function(total)]
fn SupportsActivationValue(
    ty: k::Term<ValueType>,
    compound: k::Term<CompoundValueMode>,
) -> k::Term<Bool>;

#[k::function(total)]
fn IsResourceCapability(ty: k::Term<ValueType>) -> k::Term<Bool>;

#[k::function(partial)]
fn SupportedLocalBinding(
    ty: k::Term<TypeRef>,
    types: k::Term<Substitution>,
    mutable: k::Term<Bool>,
) -> k::Term<Bool> {
    let resolved = Resolved(ty, types);
    SupportsMutableLocal(resolved) || !mutable && SupportsLocal(resolved)
}

#[k::function(total, internal)]
pub fn SupportsMutableLocal(ty: k::Term<ValueType>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn SupportsStoredValue(ty: k::Term<ValueType>) -> k::Term<Bool> {
    SupportsDataValue(ty, CompoundValue::Stored())
}

#[k::function(total)]
fn SupportsDataValue(ty: k::Term<ValueType>, enums: k::Term<CompoundValueMode>) -> k::Term<Bool>;

#[k::function(total)]
fn SupportsDataFields(
    fields: k::Term<List<RecordField>>,
    enums: k::Term<CompoundValueMode>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn ValidateCaptureData(
    ty: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity> {
    kequal::ite(
        SupportsDataValue(Resolved(ty, types), CompoundValue::Closed()),
        Validity::Ready(),
        Validity::CaptureRequired(),
    )
}

k::equations! {
    for Follow;
    follow_valid_plan: (Validity::Ready(), next) => next;
    earlier_static_error: (Validity::Invalid(reason), _) => Validity::Invalid(reason);
    later_static_error: (Validity::Unsupported(), Validity::Invalid(reason)) => Validity::Invalid(reason);
    after_unsupported_plan: (Validity::Unsupported(), Validity::Ready()) => Validity::Unsupported();
    both_unsupported: (Validity::Unsupported(), Validity::Unsupported()) => Validity::Unsupported();
    error_after_capture: (Validity::CaptureRequired(), invalid @ Validity::Invalid(_)) => invalid;
    capture_after_unsupported: (Validity::Unsupported(), Validity::CaptureRequired()) => Validity::CaptureRequired();
    lexical_carrier_after_unsupported: (Validity::Unsupported(), Validity::LexicalCarrierRequired()) => Validity::LexicalCarrierRequired();
    enum_record_coverage_after_unsupported: (Validity::Unsupported(), Validity::EnumRecordCoverageRequired()) =>
        Validity::EnumRecordCoverageRequired();
    error_after_missing_enum_record_coverage: (Validity::EnumRecordCoverageRequired(), invalid @ Validity::Invalid(_)) => invalid;
    #[k::equation(owise)]
    defer_enum_record_coverage: (Validity::EnumRecordCoverageRequired(), _) => Validity::EnumRecordCoverageRequired();
    error_after_missing_lexical_carrier: (Validity::LexicalCarrierRequired(), invalid @ Validity::Invalid(_)) => invalid;
    #[k::equation(owise)]
    defer_lexical_carrier: (Validity::LexicalCarrierRequired(), _) => Validity::LexicalCarrierRequired();
    #[k::equation(owise)]
    defer_handler_capture: (Validity::CaptureRequired(), _) => Validity::CaptureRequired();
}

k::equations! {
    for Validate;
    use Pending::*;
    scoped_value: (BlockValue(body, _), types) => Validate(body, types);
    #[cfg(typecheck_mode = "graph")]
    located_argument: (LocatedArgument(value, _, _, _), types) => Validate(value, types);
    invalid_plan: (Error(reason), _) => Validity::Invalid(reason);
    deliberate_trap: (Trap(), _) => Validity::Ready();
    coroutine_resume: (Resume(), _) => Validity::Ready();
    return_value: (Return(_, value), types) => ValidateCallBoundary(value, types);
    tail_value: (Tail(_, value), types) => ValidateCallBoundary(value, types);
    handler_tail_value: (HandlerTail(_, value), types) => ValidateCallBoundary(value, types);
    discarded_tail_value: (UnusedTail(_, value), types) => ValidateCallBoundary(value, types);
    inferred_branch_value: (InferredBranchTail(_, value), types) => ValidateCallBoundary(value, types);
    joined_control_result: (ControlResult(body, _, _), types) => Validate(body, types);
    code_after_return: (CheckRemainder(ret, rest), types) =>
        Follow(Validate(ret, types), Validate(rest, types));
    both_branches: (Branch(condition, yes, no, _), types) =>
        Follow(Validate(condition, types), Follow(Validate(yes, types), Validate(no, types)));
    optional_branch: (NoElse(condition, yes, fallback), types) =>
        Follow(Validate(condition, types), Follow(Validate(yes, types), Validate(fallback, types)));
    continued_branch: (BranchThen(branch, next), types) =>
        Follow(Validate(branch, types), Validate(next, types));
    scoped_loop: (Loop(condition, body, next), types) =>
        Follow(Validate(condition, types), Follow(Validate(body, types), Validate(next, types)));
    scoped_try: (Try(subject, handlers, next), types) =>
        Follow(Validate(subject, types), Follow(ValidateHandlers(handlers, 0, types), Validate(next, types)));
    conditional_value: (ConditionalValue(condition, yes, no, _), types) =>
        Follow(Validate(condition, types), Follow(Validate(yes, types), Validate(no, types)));
    logical_value: (Logical(_, _, _, left, right, _), types) =>
        Follow(Validate(left, types), Validate(right, types));
    joined_values: (JoinValues(condition, yes, no, _, _, ty, _), types) =>
        Validate(ConditionalValue(condition, yes, no, ty), types);
    match_arms: (Match(_, ty, subject, arms), types) =>
        Follow(ValidateCallBoundary(subject, types), ValidateMatchTypeRef(ty, arms, types));
    literal_let_else: (LetElse(value, pattern, next, fallback), types) =>
        Follow(ValidateCallBoundary(value, types),
            Follow(Validate(pattern, types), Follow(Validate(fallback, types), Validate(next, types))));
    variant_let_else: (VariantLetElse(_, value, success, fallback, _), types) =>
        Follow(ValidateCallBoundary(value, types), Follow(Validate(fallback, types), ValidateVariantBinding(success, types)));
    irrefutable_fallback: (CheckIrrefutableFallback(fallback, next), types) =>
        Follow(Validate(fallback, types), Validate(next, types));
    product_binding: (ProductBinding(_, success), types) => Validate(success, types);
    product_let_else: (ProductLetElse(_, success, fallback), types) =>
        Follow(Validate(fallback, types), Validate(success, types));
    variant_binding: (VariantBinding(_, value, success, _), types) =>
        Follow(ValidateCallBoundary(value, types), ValidateVariantBinding(success, types));
    discarded_value: (Discard(value, rest), types) => Follow(ValidateCallBoundary(value, types), Validate(rest, types));
    #[k::requires(SupportedLocalBinding(ty, types, mutable))]
    local_binding: (Binding(_, _, ty, mutable, value, rest), types) =>
        Follow(ValidateCallBoundary(value, types), Validate(rest, types));
    yield_continuation: (Yield(_, rest), types) => Validate(rest, types);
    storage_assignment: (StorageWrite(_, _, _, value, rest), types) =>
        Follow(Validate(value, types), Validate(rest, types));
    data_captured_assignment: (CapturedWrite(BindingPlace::MutableAt(_, _), _, expected, value, rest), types) =>
        Follow(ValidateCallBoundary(value, types), Follow(ValidateCaptureData(expected, types), Validate(rest, types)));
    captured_assignment: (CapturedWrite(BindingPlace::Capture(_), _, _, value, rest), types) =>
        Follow(ValidateCallBoundary(value, types), Follow(Validity::CaptureRequired(), Validate(rest, types)));
    local_assignment: (Write(_, _, actual, declaration, value, rest), types) =>
        Follow(ValidateCallBoundary(value, types), Follow(ValidateLexicalWrite(declaration, actual, types), Validate(rest, types)));
    lexical_scope_validity: (LexicalScope(_, _, rest), types) => Validate(rest, types);
    pattern_initialization: (Initialize(_, value, rest), types) => Follow(ValidateCallBoundary(value, types), Validate(rest, types));
    checked_pattern_shape: (CheckBindingType(_, _, rest), types) => Validate(rest, types);
    checked_variant_pattern_shape: (CheckVariantPatternType(_, _, _, rest), types) => Validate(rest, types);
    checked_record_irrefutability: (CheckIrrefutableRecord(_, _, _, rest), types) => Validate(rest, types);
    checked_pattern_literal: (CheckBindingLiteral(literal, rest), types) =>
        Follow(Validate(literal, types), Validate(rest, types));
    argument_reference: (Reference(BindingPlace::Argument(_), _, _), _) => Validity::Ready();
    public_argument_reference: (Reference(BindingPlace::PublicArgument(_), _, _), _) => Validity::Ready();
    checked_data_capture: (Reference(BindingPlace::CaptureAt(_, _), actual, _), types) =>
        ValidateCaptureData(actual, types);
    checked_data_place_read: (Reference(BindingPlace::MutableAt(_, _), actual, _), types) =>
        ValidateCaptureData(actual, types);
    unresolved_backend_capture: (Reference(BindingPlace::Capture(_), _, _), _) => Validity::CaptureRequired();
    stored_value_reference: (Reference(BindingPlace::Storage(_), actual, _), types) =>
        kequal::ite(SupportsStoredValue(Resolved(actual, types)), Validity::Ready(), Validity::Unsupported());
    lexical_source_reference: (LexicalReference(place, _, site, declaration, expected), types) =>
        Follow(ValidateLexicalCarrier(declaration, Expected::Inferred(site), types),
            Validate(Reference(place, Expected::Inferred(site), expected), types));
    local_reference: (Reference(BindingPlace::Local(_), actual, _), types) =>
        kequal::ite(SupportsLocal(Resolved(actual, types)), Validity::Ready(), Validity::Unsupported());
    public_local_reference: (Reference(BindingPlace::PublicLocal(_), actual, _), types) =>
        kequal::ite(SupportsLocal(Resolved(actual, types)), Validity::Ready(), Validity::Unsupported());
    function_reference: (UncalledFunction(callee, parameters, result, expected), types) =>
        kequal::ite(kequal::eq(Resolved(expected, types), CheckedFunctionSignature(callee, parameters, result, types)),
            Validity::Ready(), Validity::Unsupported());
    tuple_element_reference: (Reference(BindingPlace::Element(_, _, _), actual, _), types) =>
        kequal::ite(SupportsLocal(Resolved(actual, types)), Validity::Ready(), Validity::Unsupported());
    checked_record_projection: (Reference(BindingPlace::RecordElement(parent, parent_type, _), _, _), types) =>
        Validate(Reference(parent, parent_type, parent_type), types);
    #[cfg(not(typecheck_mode = "graph"))]
    nested_standalone_call: (call @ CallValue(_, _, _, _), types) => ValidateCallBoundary(call, types);
    resolved_invocation: (Invoke(_, arguments, _, _), types) => ValidateArguments(arguments, 0, types);
    deferred_method: (plan @ DeferredMethod(_, _, _, _, _, _), types) =>
        Validate(ResolveDeferredMethod(plan, types), types);
    resolved_method: (Method(receiver, _, arguments, _, _), types) =>
        Follow(Validate(MethodReceiver(receiver), types), ValidateArguments(arguments, 0, types));
    valid_abi_probe: (AbiProbe(receiver, _, _), types) => Validate(receiver, types);
    narrowed_abi_reference: (NarrowedReceiver(place, source_type, _, _, _), types) =>
        Validate(Reference(place, source_type, source_type), types);
    resolved_event: (Emit(_, arguments, _), types) => ValidateArguments(arguments, 0, types);
    resolved_effect: (Raise(_, arguments, _, _), types) => ValidateArguments(arguments, 0, types);
    record_fields: (Record(fields, _, _), types) => ValidateArguments(fields, 0, types);
    field_receiver: (FieldRead(receiver, _, _, _), types) => Validate(receiver, types);
    tuple_members: (Tuple(members, _), types) => ValidateTupleMembers(members, types);
    variant_fields: (Variant(_, fields, _, _, _), types) => ValidateArguments(fields, 0, types);
    resource_coercion: (ResourceCoercion(value, _, _), types) => Validate(value, types);
    integer_literal: (Number(value, ty), types) => ValidateLiteral(value, Resolved(ty, types));
    boolean_literal: (Boolean(_, _), _) => Validity::Ready();
    unit_literal: (Unit(_), _) => Validity::Ready();
    disclosed_value: (Disclosed(_, _, value), types) => Validate(value, types);
    public_value: (PublicValue(value), types) => Validate(value, types);
    annotated_initializer: (AnnotatedInitializer(value), types) => Validate(value, types);
    parenthesized: (Group(value), types) => Validate(value, types);
    signed_value: (Negation(ty, _, value, origin), types) => ValidateNegation(value, Resolved(ty, types), types, origin);
    negated_boolean: (BooleanNot(value, _), types) => Validate(value, types);
    binary_arithmetic: (Arithmetic(_, _, _, _, lhs, rhs), types) =>
        Follow(Validate(lhs, types), Validate(rhs, types));
    binary_equality: (Equality(_, _, lhs, rhs), types) =>
        Follow(Validate(lhs, types), Validate(rhs, types));
    binary_ordering: (Ordering(_, _, _, lhs, rhs), types) =>
        Follow(Validate(lhs, types), Validate(rhs, types));
    #[k::equation(owise)]
    artifact_form_not_yet_supported: (_, _) => Validity::Unsupported();
}

#[k::function(partial, internal)]
pub fn ValidateTupleMembers(
    members: k::Term<ProductPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateTupleMembers;
    validate_tuple_member: (PlannedMembers::Member(_, value, rest), types) => Follow(Validate(value, types), ValidateTupleMembers(rest, types));
    all_tuple_members_validated: (PlannedMembers::End(), _) => Validity::Ready();
}

#[k::function(partial, internal)]
pub fn ValidateArguments(
    arguments: k::Term<List<Plan>>,
    index: k::Term<Int>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateArguments;
    #[k::requires(index < list::size(arguments))]
    validate_argument: (arguments, index, types) =>
        Follow(Validate(list::get(arguments, index), types), ValidateArguments(arguments, index + 1, types));
    #[k::requires(index == list::size(arguments))]
    no_more_arguments: (arguments, index, types) => Validity::Ready();
}

#[k::equation]
fn literal_in_width(
    value: Int,
    width: IntegerType,
    k::term![ValidateLiteral(value, width)]: k::Term<PlanValidity>,
) -> k::Term<PlanValidity> {
    kequal::ite(
        value >= Minimum(width) && value < Minimum(width) + Modulus(width),
        Validity::Ready(),
        Validity::Invalid("literal-out-of-range"),
    )
}

#[k::equation]
fn negation_in_width(
    value: Plan,
    width: IntegerType,
    types: Substitution,
    origin: SourceOrigin,
    k::term![ValidateNegation(value, width, types, origin)]: k::Term<PlanValidity>,
) -> k::Term<PlanValidity> {
    ValidateSigned(value, width, Minimum(width) < 0, types, origin)
}

#[k::function(partial, internal)]
pub fn ValidateSigned(
    value: k::Term<Plan>,
    width: k::Term<IntegerType>,
    signed: k::Term<Bool>,
    types: k::Term<Substitution>,
    origin: k::Term<SourceOrigin>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateSigned;
    signed_literal: (Pending::Number(value, _), width, true, _, _) => ValidateLiteral(0 - value, width);
    unsigned_negation: (_, _, false, _, origin) => Validity::Invalid(AttributeProblem("unsigned-negation", origin));
    #[k::equation(owise)]
    signed_expression: (value, _, _, types, _) => Validate(value, types);
}

k::equations! {
    for SupportsResult;
    unit_result: (AggregateType::Unit()) => true;
    tuple_result: (AggregateType::Tuple(members)) => SupportsDataTuple(members, CompoundValue::Closed());
    record_result: (AggregateType::Record(fields)) => SupportsDataFields(fields, CompoundValue::Closed());
    enum_result: (AggregateType::Enum(_, _)) => true;

    concrete_utxo_result: (AggregateType::Resource(_)) => true;
    erased_utxo_result: (AggregateType::AnyUtxo()) => true;
    concrete_token_result: (AggregateType::ConcreteToken(_)) => true;
    nominal_abi_result: (AggregateType::Abi(_)) => true;
    #[k::equation(owise)]
    scalar_result: (ty) => SupportsScalar(ty);
}

k::equations! {
    for IsResourceCapability;
    concrete_resource: (AggregateType::Resource(_)) => true;
    erased_utxo: (AggregateType::AnyUtxo()) => true;
    token_abi: (AggregateType::AnyToken()) => true;
    concrete_token: (AggregateType::ConcreteToken(_)) => true;
    #[k::equation(owise)]
    not_resource_capability: (_) => false;
}

k::equations! {
    for SupportsActivationValue;
    unit_local: (AggregateType::Unit(), _) => true;
    #[k::requires(IsResourceCapability(ty))]
    resource_capability: (ty, _) => true;
    nominal_abi_local: (AggregateType::Abi(_), _) => true;
    enum_value: (AggregateType::Enum(_, _), _) => true;
    immutable_function_value: (Signature::CallableSignature(_, _, _), CompoundValue::ImmutableLocal()) => true;
    #[k::equation(owise)]
    value_type: (ty, compound) => SupportsDataValue(ty, compound);
}

k::equations! {
    for SupportsMutableLocal;
    mutable_erased_utxo: (AggregateType::AnyUtxo()) => true;
    mutable_nominal_abi: (AggregateType::Abi(_)) => true;
    #[k::equation(owise)]
    mutable_value_type: (ty) => SupportsDataValue(ty, CompoundValue::Closed());
}

#[k::function(partial)]
fn ValidateMatchTypeRef(
    ty: k::Term<TypeRef>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateMatchTypeRef;
    #[k::requires(crate::control::HasProjectedRecordArm(arms))]
    resolved_enum_record_match: (ty, arms, types) =>
        ValidateEnumRecordArms(CanCheckEnumRecordCoverage(SolvedCoverageSubject(ty, types), arms), arms, types);
    #[k::requires(!crate::control::HasProjectedRecordArm(arms))]
    solved_match_subject: (ty, arms, types @ Types::Substitution(bindings, _)) =>
        ValidateSolvedMatch(Walk(ty, bindings), arms, types);
}

#[k::function(partial)]
fn ValidateSolvedMatch(
    ty: k::Term<TypeRef>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateSolvedMatch;
    resolved_record_match: (Expected::NamedRecord(_, _), arms, types) => ValidateRecordMatchArms(arms, types);
    #[k::equation(owise)]
    existing_solved_match: (ty, arms, types) => ValidateMatch(Resolved(ty, types), arms, types);
}

#[k::function(partial)]
fn ValidateEnumRecordArms(
    coverage_available: k::Term<Bool>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateEnumRecordArms;
    checked_enum_record_bodies: (true, arms, types) => ValidateEnumArms(arms, types);
    deferred_enum_record_coverage: (false, arms, types) =>
        Follow(ValidateEnumArms(arms, types), Validity::EnumRecordCoverageRequired());
}

#[k::function(partial)]
fn ValidateRecordMatchArms(
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateRecordMatchArms;
    validate_named_record_match_row: (PlannedArm::Record(_, _, _, _, body, rest), types) =>
        Follow(Validate(body, types), ValidateRecordMatchArms(rest, types));
    validate_record_catch_all_row: (PlannedArm::CatchAll(body, rest), types) =>
        Follow(Validate(body, types), ValidateRecordMatchArms(rest, types));
    validate_record_match_end: (PlannedArm::End(), _) => Validity::Ready();
    #[k::equation(owise)]
    unsupported_record_match_row: (_, _) => Validity::Unsupported();
}

#[k::function(partial)]
fn ValidateLexicalWrite(
    declaration: k::Term<TypeRef>,
    instance: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateLexicalWrite;
    inferred_write_carrier: (declaration @ Expected::Inferred(_), Expected::Inferred(site), types) =>
        ValidateLexicalCarrier(declaration, crate::plan::LexicalWriteInstance(site), types);
    #[k::equation(owise)]
    fixed_write_carrier: (_, _, _) => Validity::Ready();
}

#[k::function(partial)]
fn ValidateLexicalCarrier(
    declaration: k::Term<TypeRef>,
    instance: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity> {
    kequal::ite(
        kequal::eq(Resolved(declaration, types), Resolved(instance, types)),
        Validity::Ready(),
        Validity::LexicalCarrierRequired(),
    )
}

#[k::function(partial, internal)]
pub fn ValidateMatch(
    ty: k::Term<ValueType>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

#[k::function(partial, internal)]
pub fn ValidateVariantBinding(
    arm: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateVariantBinding;
    checked_variant: (PlannedArm::Variant(_, _, _, _, next, _, _), types) => Validate(next, types);
    invalid_variant: (PlannedArm::Invalid(reason), _) => Validity::Invalid(reason);
    invalid_variant_payload: (PlannedArm::InvalidVariantPayload(_, _, reason, _, _), _) => Validity::Invalid(reason);
    unsupported_variant: (PlannedArm::Unsupported(), _) => Validity::Unsupported();
}

#[k::function(partial, internal)]
pub fn ValidateEnumArms(
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateMatch;
    checked_enum: (AggregateType::Enum(_, _), arms, types) => ValidateEnumArms(arms, types);
    checked_boolean: (Type::Bool(), arms, types) =>
        ValidateScalarArms(arms, types, set::empty(), 2);
    checked_unit: (AggregateType::Unit(), arms, types) =>
        ValidateScalarArms(arms, types, set::empty(), 1);
    checked_tuple: (AggregateType::Tuple(_), arms, types) =>
        ValidateProductArms(arms, types, [Region::Region(map::empty())]);
    #[k::equation(owise)]
    other_matches: (_, _, _) => Validity::Unsupported();
}

#[k::function(partial, internal)]
pub fn ValidateProductArms(
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
    remaining: k::Term<List<ProductRegion>>,
) -> k::Term<PlanValidity>;

#[k::function(partial, internal)]
pub fn ValidateProductCoverage(
    coverage: k::Term<ProductCoverage>,
    body: k::Term<Plan>,
    rest: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateProductArms;
    exhausted_product: (PlannedArm::End(), _, []) => Validity::Ready();
    missing_product_cells: (PlannedArm::End(), _, [_, _rest @ ..]) => Validity::Invalid("non-exhaustive-match");
    product_arm: (PlannedArm::Product(tests, body, rest), types, remaining) =>
        ValidateProductCoverage(SubtractProductTests(remaining, tests), body, rest, types);
    all_product_cells: (PlannedArm::CatchAll(body, rest), types, remaining) =>
        ValidateProductCoverage(SubtractProductTests(remaining, ProductTest::End()), body, rest, types);
    #[k::equation(owise)]
    unsupported_product_arm: (_, _, _) => Validity::Unsupported();
}

k::equations! {
    for ValidateProductCoverage;
    supported_product_arm: (Coverage::Remaining(true, remaining), body, rest, types) =>
        Follow(Validate(body, types), ValidateProductArms(rest, types, remaining));
    redundant_product_arm: (Coverage::Remaining(false, _), _, _, _) => Validity::Invalid("unreachable-pattern");
}

#[k::equation]
fn checked_integer_match(
    width: IntegerType,
    arms: ArmPlan,
    types: Substitution,
    k::term![ValidateMatch(width, arms, types)]: k::Term<PlanValidity>,
) -> k::Term<PlanValidity> {
    // The native exhaustiveness checker requires a catch-all for integers.
    ValidateScalarArms(arms, types, set::empty(), 0)
}

#[k::function(partial, internal)]
pub fn ValidateScalarArms(
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
    seen: k::Term<Set<Int>>,
    exhaustive_count: k::Term<Int>,
) -> k::Term<PlanValidity>;

#[k::function(partial, internal)]
pub fn ScalarPatternKey(pattern: k::Term<Plan>) -> k::Term<Int>;

k::equations! {
    for ScalarPatternKey;
    integer_pattern: (Pending::Number(value, _)) => value;
    false_pattern: (Pending::Boolean(false, _)) => 0;
    true_pattern: (Pending::Boolean(true, _)) => 1;
    unit_pattern: (Pending::Unit(_)) => 0;
}

k::equations! {
    for ValidateScalarArms;
    #[k::requires(count > 0 && set::size(seen) == count)]
    exhausted_scalar: (PlannedArm::End(), _, seen, count) => Validity::Ready();
    #[k::requires(count == 0 || set::size(seen) != count)]
    empty_or_nonexhaustive_scalar: (PlannedArm::End(), _, seen, count) => Validity::Invalid("non-exhaustive-match");
    #[k::requires(count > 0 && set::size(seen) == count)]
    unreachable_scalar_literal: (PlannedArm::Literal(_, _, _), _, seen, count) =>
        Validity::Invalid("unreachable-pattern");
    #[k::requires(count == 0 || set::size(seen) != count)]
    scalar_literal_arm: (PlannedArm::Literal(pattern, body, rest), types, seen, count) =>
        Follow(Validate(pattern, types),
            ValidateScalarLiteral(ScalarPatternKey(pattern), body, rest, types, seen, count));
    scalar_catch_all: (PlannedArm::CatchAll(body, rest), types, seen, count) =>
        ValidateCatchAll(count == 0 || set::size(seen) != count, body, rest, types);
    #[k::equation(owise)]
    unsupported_scalar_arm: (_, _, _, _) => Validity::Unsupported();
}

#[k::function(partial, internal)]
pub fn ValidateCatchAll(
    reachable: k::Term<Bool>,
    body: k::Term<Plan>,
    rest: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateCatchAll;
    final_catch_all: (true, body, PlannedArm::End(), types) => Validate(body, types);
    #[k::equation(owise)]
    unreachable_scalar_catch_all: (_, _, _, _) => Validity::Invalid("unreachable-pattern");
}

#[k::function(partial, internal)]
pub fn ValidateScalarLiteral(
    value: k::Term<Int>,
    body: k::Term<Plan>,
    rest: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
    seen: k::Term<Set<Int>>,
    count: k::Term<Int>,
) -> k::Term<PlanValidity>;

k::equations! {
    for ValidateScalarLiteral;
    #[k::requires(set::contains(value, seen))]
    duplicate_scalar_literal: (value, _, _, _, seen, _) => Validity::Invalid("unreachable-pattern");
    #[k::equation(owise)]
    new_scalar_literal: (value, body, rest, types, seen, count) =>
        Follow(Validate(body, types), ValidateScalarArms(rest, types, set::union(seen, set::item(value)), count));
}

k::equations! {
    for ValidateEnumArms;
    resolved_case: (PlannedArm::Variant(_, _, _, _, body, rest, _), types) =>
        Follow(Validate(body, types), ValidateEnumArms(rest, types));
    enum_default: (PlannedArm::CatchAll(body, rest), types) =>
        Follow(Validate(body, types), ValidateEnumArms(rest, types));
    all_enum_bodies: (PlannedArm::End(), _) => Validity::Ready();
    #[k::equation(owise)]
    other_arm_patterns: (_, _) => Validity::Unsupported();
}

k::equations! {
    for SupportsDataValue;
    component_unit_value: (AggregateType::Unit(), _) => true;
    component_record: (AggregateType::Record(fields), enums) => SupportsDataFields(fields, enums);
    component_tuple: (AggregateType::Tuple(members), enums) => SupportsDataTuple(members, enums);
    #[k::requires(list::size(variants) > 0)]
    stored_enum: (AggregateType::Enum(_, variants), mode @ CompoundValue::Stored()) =>
        SupportsEnumVariants(variants, mode);
    immutable_local_enum: (AggregateType::Enum(_, _), CompoundValue::ImmutableLocal()) => true;
    nominal_abi_in_local_aggregate: (AggregateType::Abi(_), CompoundValue::ImmutableLocal()) => true;
    closed_enum: (AggregateType::Enum(_, variants), mode @ CompoundValue::Closed()) =>
        SupportsEnumVariants(variants, mode);
    #[k::equation(owise)]
    component_scalar: (ty, _) => SupportsScalar(ty);
}

#[k::function(total)]
fn SupportsDataTuple(
    members: k::Term<ValueTypes>,
    enums: k::Term<CompoundValueMode>,
) -> k::Term<Bool>;

k::equations! {
    for SupportsDataTuple;
    tuple_data_member: (Members::More(ty, rest), enums) => SupportsDataValue(ty, enums) && SupportsDataTuple(rest, enums);
    no_more_data_members: (Members::End(), _) => true;
}

k::equations! {
    for SupportsDataFields;
    field_data_type: ([Field::Named(_, ty), rest @ ..], enums) => SupportsDataValue(ty, enums) && SupportsDataFields(rest, enums);
    checked_data_fields: ([], _) => true;
}

#[k::function(total)]
fn SupportsEnumVariants(
    variants: k::Term<List<EnumVariant>>,
    mode: k::Term<CompoundValueMode>,
) -> k::Term<Bool>;

k::equations! {
    for SupportsEnumVariants;
    closed_variant: ([Variant::Case(_, payload), rest @ ..], mode) =>
        SupportsEnumPayload(payload, mode) && SupportsEnumVariants(rest, mode);
    all_variants_closed: ([], _) => true;
}

#[k::function(total)]
fn SupportsEnumPayload(
    payload: k::Term<VariantPayload>,
    mode: k::Term<CompoundValueMode>,
) -> k::Term<Bool>;

k::equations! {
    for SupportsEnumPayload;
    unit_payload: (Payload::Unit(), _) => true;
    closed_tuple_payload: (Payload::Tuple(members), mode) => SupportsDataTuple(members, mode);
    closed_record_payload: (Payload::Record(fields), mode) => SupportsDataFields(fields, mode);
}

#[k::equation]
fn known_scalar(ty: PrimitiveType, k::term![SupportsScalar(ty)]: k::Term<Bool>) -> k::Term<Bool> {
    true
}

k::equations! {
    for SupportsScalar;
    #[k::equation(owise)]
    other_type: (_) => false;
}

#[k::function(partial, internal)]
pub fn ValidateCallBoundary(
    value: k::Term<Plan>,
    types: k::Term<Substitution>,
) -> k::Term<PlanValidity>;

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for ValidateCallBoundary;
    direct_call: (Pending::CallValue(_, actual, _, _), types) =>
        kequal::ite(SupportsResult(Resolved(actual, types)), Validity::Ready(), Validity::Unsupported());
}

k::equations! {
    for ValidateCallBoundary;
    coerced_value: (Pending::ResourceCoercion(value, _, _), types) => ValidateCallBoundary(value, types);
    #[k::equation(owise)]
    ordinary_value: (value, types) => Validate(value, types);
}
