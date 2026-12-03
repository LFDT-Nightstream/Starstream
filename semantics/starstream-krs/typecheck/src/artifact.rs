//! Construct the shared artifact from statically validated plans.

use crate::capture::{BodySlots, CaptureSlot, CaptureUse, LocalSlot, Slots};
use crate::invoke::{MethodArgument, MethodReceiver, PreparedMethodArgument, ResolveDeferredMethod};
use crate::names::IdentifierText;
use crate::control::{ArmPlan, BlockResult, PlannedArm, WithVariantFallback};
use crate::effects::TypedHandlers;
use crate::record::{RecordSelection, SelectRecordField, SelectedField};
use crate::plan::{
    Binding, BindingName, BindingPlace, Collect, Destination, EmptyTail, Lexical, Pending, Plan, PlanBody,
};
use crate::product::{PlannedMembers, ProductPlan, ProductTest, ProductTests};
use crate::types::{Empty, Expected, IsResourceUpcast, Resolved, Solution, Solved, Substitution, TypeRef};
use crate::validate::{PlanValidity, SupportsResult, Validate, Validity};
use crate::variants::{FieldSlot, PlannedVariantBinding};
use k::builtin::{Bool, Int, List, Map, Set, list, map, set, string};
use starstream_syntax::{Body, BracedBlock, BracedBlockSyntax, PrimitiveType, Type};
use starstream_typed_ast::call::Origin;
use starstream_typed_ast::aggregate::{Arm as VariantArm, Binding as VariantBinding, TypedVariantArm, TypedVariantBinding};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{
    Body as TypedBlock, CheckedResult, Expr as TypedExpr, Operation as TypedOperation, ResultType,
    TypedBody, TypedExpression,
};

#[k::function(partial, internal)]
pub fn AsResult(ty: k::Term<ValueType>) -> k::Term<CheckedResult>;

k::equations! {
    for AsResult;
    unit_result: (AggregateType::Unit()) => ResultType::Unit();
    tuple_result: (AggregateType::Tuple(members)) => ResultType::Tuple(members);
    record_result: (AggregateType::Record(fields)) => ResultType::Record(fields);
    enum_result: (AggregateType::Enum(representation, variants)) => ResultType::Enum(representation, variants);

    concrete_utxo_result: (AggregateType::Resource(declaration)) => ResultType::Resource(declaration);
    erased_utxo_result: (AggregateType::AnyUtxo()) => ResultType::AnyUtxo();
    nominal_abi_result: (AggregateType::Abi(declaration)) => ResultType::Abi(declaration);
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
    locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

#[k::function(partial, internal)]
pub fn TypedValueOf(
    plan: k::Term<Plan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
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
    number_handler_tail_value: (Pending::HandlerTail(_, value), locals) => NumberCallValue(value, locals);
    number_return_value: (Pending::Return(_, value), locals) => NumberCallValue(value, locals);
    number_unused_value: (Pending::UnusedTail(_, value), locals) => NumberCallValue(value, locals);
    number_inferred_branch_tail: (Pending::InferredBranchTail(_, value), locals) => NumberCallValue(value, locals);
    number_joined_control: (Pending::ControlResult(body, _, _), locals) => NumberLocals(body, locals);
    number_reachable_return: (Pending::CheckRemainder(ret, _), locals) => NumberLocals(ret, locals);
    number_binding: (Pending::Binding(_, slot, _, _, value, next), locals) =>
        NumberLocals(next, NumberCallValue(value, map::update(locals, slot, map::size(locals))));
    number_after_assignment: (Pending::Write(_, _, _, _, value, next), locals) => NumberLocals(next, NumberCallValue(value, locals));
    number_pattern_slot: (Pending::Initialize(slot, value, next), locals) =>
        NumberLocals(next, NumberCallValue(value, map::update(locals, slot, map::size(locals))));
    number_after_pattern_shape: (Pending::CheckBindingType(_, _, next), locals) => NumberLocals(next, locals);
    number_after_yield: (Pending::Yield(_, next), locals) => NumberLocals(next, locals);
    number_after_storage_write: (Pending::StorageWrite(_, _, _, value, next), locals) => NumberLocals(next, NumberValueBlocks(value, locals));
    number_after_discard: (Pending::Discard(value, next), locals) => NumberLocals(next, NumberCallValue(value, locals));
    number_branches: (Pending::Branch(condition, yes, no), locals) =>
        NumberLocals(no, NumberLocals(yes, NumberValueBlocks(condition, locals)));
    number_optional_branch: (Pending::NoElse(condition, yes, fallback), locals) =>
        NumberLocals(fallback, NumberLocals(yes, NumberValueBlocks(condition, locals)));
    number_followed_branch: (Pending::BranchThen(branch, next), locals) =>
        NumberLocals(next, NumberLocals(branch, locals));
    number_loop: (Pending::Loop(condition, body, next), locals) =>
        NumberLocals(next, NumberLocals(body, NumberValueBlocks(condition, locals)));
    number_try: (Pending::Try(subject, _, next), locals) =>
        NumberLocals(next, NumberLocals(subject, locals));
    number_match: (Pending::Match(slot, _, subject, arms), locals) => NumberMatchLocals(arms, slot, NumberCallValue(subject, locals));
    number_let_else: (Pending::LetElse(value, _, next, fallback), locals) =>
        NumberLocals(next, NumberLocals(fallback, NumberCallValue(value, locals)));
    number_variant_let_else: (Pending::VariantLetElse(_, value, success, fallback), locals) =>
        NumberArms(success, NumberLocals(fallback, NumberCallValue(value, locals)));
    number_variant_binding: (Pending::VariantBinding(_, value, success), locals) =>
        NumberArms(success, NumberCallValue(value, locals));
    #[k::equation(owise)]
    no_declaration: (_, locals) => locals;
}

k::equations! {
    for TypedBlockOf;
    coroutine_resume: (Pending::Resume(), _, _) => TypedBlock::Resume();
    binding: (Pending::Binding(name, slot, ty, mutable, value, next), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBinding(IdentifierText(name), LocalSlot(locals, slot),
            Resolved(ty, types), mutable, TypedValueOf(value, types, locals), TypedBlockOf(next, types, locals)));
    assignment: (Pending::Write(slot, _, actual, expected, value, next), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Assign(LocalSlot(locals, slot),
            TypedResourceCoercion(TypedValueOf(value, types, locals), Resolved(actual, types), Resolved(expected, types)),
            TypedBlockOf(next, types, locals)));
    pattern_initialization: (Pending::Initialize(slot, value, next), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Assign(LocalSlot(locals, slot), TypedValueOf(value, types, locals), TypedBlockOf(next, types, locals)));
    solved_pattern_shape: (Pending::CheckBindingType(_, _, next), types, locals) => TypedBlockOf(next, types, locals);
    yield_continuation: (Pending::Yield(abis, next), types, locals) =>
        TypedBlock::Yield(abis, TypedBlockOf(next, types, locals));
    storage_assignment: (Pending::StorageWrite(field, _, _, value, next), types, locals) =>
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
    inferred_branch_tail: (Pending::InferredBranchTail(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Tail(TypedValueOf(value, types, locals)));
    joined_control: (Pending::ControlResult(body, _, _), types, locals) => TypedBlockOf(body, types, locals);
    handler_tail: (Pending::HandlerTail(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Tail(TypedValueOf(value, types, locals)));
    explicit_return: (Pending::Return(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Return(TypedValueOf(value, types, locals)));
    conditional: (Pending::Branch(condition, yes, no), types, locals) =>
        TypedBlock::If(TypedValueOf(condition, types, locals), TypedBlockOf(yes, types, locals), TypedBlockOf(no, types, locals));
    optional_conditional: (Pending::NoElse(condition, yes, fallback), types, locals) =>
        TypedBlock::If(TypedValueOf(condition, types, locals), TypedBlockOf(yes, types, locals), TypedBlockOf(fallback, types, locals));
    followed_conditional: (Pending::BranchThen(Pending::Branch(condition, yes, no), next), types, locals) =>
        TypedBlock::IfThen(TypedValueOf(condition, types, locals),
            TypedBlockOf(yes, types, locals), TypedBlockOf(no, types, locals), TypedBlockOf(next, types, locals));
    followed_optional_conditional: (Pending::BranchThen(Pending::NoElse(condition, yes, fallback), next), types, locals) =>
        TypedBlock::IfThen(TypedValueOf(condition, types, locals),
            TypedBlockOf(yes, types, locals), TypedBlockOf(fallback, types, locals), TypedBlockOf(next, types, locals));
    loop_body: (Pending::Loop(condition, body, next), types, locals) =>
        TypedBlock::While(TypedValueOf(condition, types, locals), TypedBlockOf(body, types, locals), TypedBlockOf(next, types, locals));
    try_body: (Pending::Try(subject, handlers, next), types, locals) =>
        TypedBlock::TryWith(TypedBlockOf(subject, types, locals), TypedHandlers(handlers, 0, types, locals), TypedBlockOf(next, types, locals));
    match_body: (Pending::Match(slot, ty, subject, arms), types, locals) =>
        BeforeCallValue(subject, types, locals,
            TypedMatch(Resolved(ty, types), slot, TypedValueOf(subject, types, locals), arms, types, locals));
    literal_let_else: (Pending::LetElse(value, pattern, next, fallback), types, locals) =>
        BeforeCallValue(value, types, locals,
            TypedBlock::If(
                TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(),
                    TypedValueOf(value, types, locals), TypedValueOf(pattern, types, locals)),
                TypedBlockOf(next, types, locals), TypedBlockOf(fallback, types, locals)));
    variant_let_else: (Pending::VariantLetElse(ty, value, success, fallback), types, locals) =>
        BeforeCallValue(value, types, locals, PublishVariantBinding(Resolved(ty, types),
            TypedValueOf(value, types, locals), WithVariantFallback(success, fallback), types, locals));
    variant_binding: (Pending::VariantBinding(ty, value, success), types, locals) =>
        BeforeCallValue(value, types, locals, PublishVariantBinding(Resolved(ty, types),
            TypedValueOf(value, types, locals), success, types, locals));
}

#[k::function(partial, internal)]
pub fn PublishVariantBinding(
    ty: k::Term<ValueType>, subject: k::Term<TypedExpression>, arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>, locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

k::equations! {
    for PublishVariantBinding;
    branch_by_variant: (AggregateType::Enum(_, _), subject, arms, types, locals) =>
        TypedBlock::MatchVariants(subject, TypedVariantArms(arms, types, locals));
}

#[k::function(partial, internal)]
pub fn TypedMatch(
    ty: k::Term<ValueType>, subject_slot: k::Term<Int>, subject: k::Term<TypedExpression>,
    arms: k::Term<ArmPlan>, types: k::Term<Substitution>, locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

k::equations! {
    for TypedMatch;
    #[k::requires(!HasCatchAllArm(arms))]
    variant_match: (AggregateType::Enum(_, _), _, subject, arms, types, locals) =>
        TypedBlock::MatchVariants(subject, TypedVariantArms(arms, types, locals));
    #[k::requires(HasCatchAllArm(arms))]
    variant_match_with_default: (ty @ AggregateType::Enum(_, _), slot, subject, arms, types, locals) =>
        TypedBlock::Assign(LocalSlot(locals, slot), subject,
            TypedBlock::MatchVariants(TypedLocalValue(LocalSlot(locals, slot), ty),
                TypedVariantArms(arms, types, locals)));
    #[k::equation(owise)]
    conditional_match: (ty, slot, subject, arms, types, locals) =>
        TypedBlock::Assign(LocalSlot(locals, slot), subject,
            TypedConditionalArms(TypedLocalValue(LocalSlot(locals, slot), ty), arms, types, locals));
}

#[k::function(partial, internal)]
pub fn TypedConditionalArms(
    subject: k::Term<TypedExpression>, arms: k::Term<ArmPlan>, types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

k::equations! {
    for TypedConditionalArms;
    // Exhaustiveness checking guarantees a match at the final arm.
    final_literal: (_, PlannedArm::Literal(_, body, PlannedArm::End()), types, locals) => TypedBlockOf(body, types, locals);
    final_product: (_, PlannedArm::Product(_, body, PlannedArm::End()), types, locals) => TypedBlockOf(body, types, locals);
    final_binding: (_, PlannedArm::CatchAll(body, PlannedArm::End()), types, locals) => TypedBlockOf(body, types, locals);
    #[k::equation(owise)]
    compare_literal: (subject, PlannedArm::Literal(pattern, body, rest), types, locals) =>
        TypedBlock::If(TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(), subject, TypedValueOf(pattern, types, locals)),
            TypedBlockOf(body, types, locals), TypedConditionalArms(subject, rest, types, locals));
    #[k::equation(owise)]
    compare_product: (subject, PlannedArm::Product(tests, body, rest), types, locals) =>
        TypedBlock::If(TypedProductTests(tests, types, locals),
            TypedBlockOf(body, types, locals), TypedConditionalArms(subject, rest, types, locals));
}

#[k::function(partial, internal)]
pub fn TypedProductTests(
    tests: k::Term<ProductTests>, types: k::Term<Substitution>, locals: k::Term<BodySlots>,
) -> k::Term<TypedExpression>;

#[k::function(partial, internal)]
pub fn TypedBooleanTest(
    value: k::Term<TypedExpression>, expected: k::Term<Bool>, rest: k::Term<ProductTests>,
    types: k::Term<Substitution>, locals: k::Term<BodySlots>,
) -> k::Term<TypedExpression>;

k::equations! {
    for TypedProductTests;
    compare_field_value: (ProductTest::Boolean(place, ty, expected, rest), types, locals) =>
        TypedBooleanTest(TypedValueOf(Pending::Reference(place, ty, ty), types, locals), expected, rest, types, locals);
    no_field_tests: (ProductTest::End(), _, _) => TypedExpr::Boolean(true);
}

k::equations! {
    for TypedBooleanTest;
    final_field_test: (value, expected, ProductTest::End(), _, _) =>
        TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(), value, TypedExpr::Boolean(expected));
    remaining_field_tests: (value, expected, rest @ ProductTest::Boolean(_, _, _, _), types, locals) =>
        TypedExpr::If(TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(), value, TypedExpr::Boolean(expected)),
            TypedProductTests(rest, types, locals), TypedExpr::Boolean(false), Type::Bool());
}

k::equations! {
    for TypedValueOf;
    scoped_value: (Pending::BlockValue(body, _), types, locals) =>
        TypedExpr::Block(TypedBlockOf(body, types, locals), Resolved(BlockResult(body), types));
    resource_coercion: (Pending::ResourceCoercion(value, actual, target), types, locals) =>
        TypedResourceCoercion(TypedValueOf(value, types, locals), Resolved(actual, types), target);
    record_literal: (Pending::Record(fields, actual, _), types, locals) =>
        TypedExpr::Record(TypedArguments(fields, 0, types, locals), actual);
    record_field: (Pending::FieldRead(receiver, owner, name, _), types, locals) =>
        PublishRecordField(TypedValueOf(receiver, types, locals), SelectRecordField(Expected::Fixed(Resolved(owner, types)), name));
    tuple_literal: (Pending::Tuple(members, expected), types, locals) =>
        TypedExpr::Tuple(TypedTupleMembers(members, types, locals), Resolved(expected, types));
    variant_literal: (Pending::Variant(index, fields, actual, _, _), types, locals) =>
        TypedExpr::Variant(index, TypedArguments(fields, 0, types, locals), Resolved(actual, types));
    returned_call_value: (Pending::CallValue(_, ty, _, site), types, locals) =>
        CallResultValue(Resolved(ty, types), LocalSlot(locals, site));
    invocation: (Pending::Invoke(callee, args, actual, _), types, locals) =>
        TypedExpr::Call(callee, TypedArguments(args, 0, types, locals), Resolved(actual, types), Origin::Unlocated());
    resolved_method_invocation: (plan @ Pending::DeferredMethod(_, _, _, _, _, _), types, locals) =>
        TypedValueOf(ResolveDeferredMethod(plan, types), types, locals);
    method_invocation: (Pending::Method(receiver, callee, args, actual, _), types, locals) =>
        TypedExpr::MethodCall(TypedValueOf(MethodReceiver(receiver), types, locals), callee, TypedArguments(args, 0, types, locals),
            Resolved(actual, types), Origin::Unlocated());
    abi_probe: (Pending::AbiProbe(receiver, _, methods), types, locals) =>
        TypedExpr::HasAbi(TypedValueOf(receiver, types, locals), methods);
    narrowed_abi: (Pending::NarrowedReceiver(place, source_type, Expected::Fixed(AggregateType::Abi(declaration)), _, _), types, locals) =>
        TypedExpr::NarrowedAbi(TypedValueOf(Pending::Reference(place, source_type, source_type), types, locals), declaration);
    emit_event: (Pending::Emit(event, args, _), types, locals) =>
        TypedExpr::Emit(event, TypedArguments(args, 0, types, locals));
    raise_effect: (Pending::Raise(effect, args, actual, _), types, locals) =>
        TypedExpr::Raise(effect, TypedArguments(args, 0, types, locals), Resolved(actual, types));
    explicit_trap: (Pending::Trap(), _, _) => TypedExpr::Error();
    conditional_value: (Pending::ConditionalValue(condition, yes, no, ty), types, locals) =>
        TypedExpr::If(TypedValueOf(condition, types, locals), TypedValueOf(yes, types, locals),
            TypedValueOf(no, types, locals), Resolved(ty, types));
    joined_values: (Pending::JoinValues(condition, yes, no, _, _, ty, _), types, locals) =>
        TypedValueOf(Pending::ConditionalValue(condition, yes, no, ty), types, locals);
    unit: (Pending::Unit(_), _, _) => TypedExpr::Unit();
    captured_scalar: (Pending::Reference(place @ BindingPlace::CaptureAt(_, _), ty, _), types, locals) =>
        TypedExpr::CaptureRead(CaptureSlot(locals, place), ScalarType(ty, types));
    local: (Pending::Reference(BindingPlace::Local(slot), ty, _), types, locals) =>
        TypedLocalValue(LocalSlot(locals, slot), Resolved(ty, types));
    public_local: (Pending::Reference(BindingPlace::PublicLocal(slot), ty, _), types, locals) =>
        TypedLocalValue(LocalSlot(locals, slot), Resolved(ty, types));
    tuple_projection: (Pending::Reference(BindingPlace::Element(parent, parent_type, index), ty, _), types, locals) =>
        TypedExpr::TupleElement(TypedValueOf(Pending::Reference(parent, parent_type, parent_type), types, locals), index, Resolved(ty, types));
    argument: (Pending::Reference(BindingPlace::Argument(slot), ty, _), types, _) =>
        TypedArgumentValue(slot, Resolved(ty, types));
    public_argument: (Pending::Reference(BindingPlace::PublicArgument(slot), ty, _), types, _) =>
        TypedArgumentValue(slot, Resolved(ty, types));
    storage: (Pending::Reference(BindingPlace::Storage(field), ty, _), types, _) =>
        TypedExpr::StorageRead(field, Resolved(ty, types));
    integer: (Pending::Number(value, ty), types, _) => TypedExpr::Integer(value, ScalarType(ty, types));
    signed_literal: (Pending::Negation(ty, _, Pending::Number(value, _)), types, _) =>
        TypedExpr::Integer(0 - value, ScalarType(ty, types));
    #[k::equation(owise)]
    unary_minus: (Pending::Negation(ty, _, value), types, locals) =>
        TypedExpr::Negate(ScalarType(ty, types), TypedValueOf(value, types, locals));
    unary_not: (Pending::BooleanNot(value, _), types, locals) =>
        TypedExpr::If(TypedValueOf(value, types, locals), TypedExpr::Boolean(false), TypedExpr::Boolean(true), Type::Bool());
    boolean: (Pending::Boolean(value, _), _, _) => TypedExpr::Boolean(value);
    disclosure: (Pending::Disclosed(_, value), types, locals) =>
        TypedExpr::Disclose(TypedValueOf(value, types, locals));
    checked_public_value: (Pending::PublicValue(value), types, locals) => TypedValueOf(value, types, locals);
    grouping: (Pending::Group(value), types, locals) => TypedValueOf(value, types, locals);
    arithmetic: (Pending::Arithmetic(op, ty, _, lhs, rhs), types, locals) =>
        TypedExpr::Binary(op, ScalarType(ty, types), TypedValueOf(lhs, types, locals), TypedValueOf(rhs, types, locals));
    equality: (Pending::Equality(_, _, lhs, rhs), types, locals) =>
        TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(), TypedValueOf(lhs, types, locals), TypedValueOf(rhs, types, locals));
    ordering: (Pending::Ordering(operator, _, operand_type, lhs, rhs), types, locals) =>
        TypedExpr::Binary(operator, ScalarType(operand_type, types), TypedValueOf(lhs, types, locals), TypedValueOf(rhs, types, locals));
}

#[k::function(partial, internal)]
pub fn PublishRecordField(receiver: k::Term<TypedExpression>, field: k::Term<RecordSelection>) -> k::Term<TypedExpression>;

k::equations! {
    for PublishRecordField;
    checked_record_field: (receiver, SelectedField::Found(index, ty)) => TypedExpr::RecordField(receiver, index, ty);
}

#[k::function(partial, internal)]
pub fn TypedTupleMembers(
    members: k::Term<ProductPlan>, types: k::Term<Substitution>, locals: k::Term<BodySlots>,
) -> k::Term<List<TypedExpression>>;

k::equations! {
    for TypedTupleMembers;
    publish_tuple_member: (PlannedMembers::Member(_, value, rest), types, locals) =>
        list::concat(list::item(TypedValueOf(value, types, locals)), TypedTupleMembers(rest, types, locals));
    no_more_typed_tuple_members: (PlannedMembers::End(), _, _) => [];
}

#[k::function(total, internal)]
pub fn TypedResourceCoercion(value: k::Term<TypedExpression>, actual: k::Term<ValueType>, target: k::Term<ValueType>) -> k::Term<TypedExpression> {
    if IsResourceUpcast(actual, target) { TypedExpr::ResourceUpcast(value, target) } else { value }
}

#[k::function(partial, internal)]
pub fn TypedBinding(
    name: k::Term<string::String>,
    slot: k::Term<Int>,
    ty: k::Term<ValueType>,
    mutable: k::Term<k::builtin::Bool>,
    value: k::Term<TypedExpression>,
    next: k::Term<TypedBody>,
) -> k::Term<TypedBody>;

#[k::equation]
fn scalar_binding(
    name: string::String,
    slot: Int,
    ty: PrimitiveType,
    mutable: k::builtin::Bool,
    value: TypedExpression,
    next: TypedBody,
    k::term![TypedBinding(name, slot, ty, mutable, value, next)]: k::Term<TypedBody>,
) -> k::Term<TypedBody> {
    TypedBlock::Let(name, slot, ty, mutable, value, next)
}

k::equations! {
    for TypedBinding;
    unit_binding: (name, slot, ty @ AggregateType::Unit(), false, value, next) =>
        TypedBlock::LetValue(name, slot, ty, false, value, next);
    resource_binding: (name, slot, AggregateType::Resource(declaration), false, value, next) =>
        TypedBlock::LetResource(name, slot, declaration, value, next);
    record_binding: (name, slot, ty @ AggregateType::Record(_), mutable, value, next) =>
        TypedBlock::LetValue(name, slot, ty, mutable, value, next);
    tuple_binding: (name, slot, AggregateType::Tuple(members), mutable, value, next) =>
        TypedBlock::LetValue(name, slot, AggregateType::Tuple(members), mutable, value, next);
    enum_binding: (name, slot, ty @ AggregateType::Enum(_, _), mutable, value, next) =>
        TypedBlock::LetValue(name, slot, ty, mutable, value, next);
    erased_utxo_binding: (name, slot, ty @ AggregateType::AnyUtxo(), mutable, value, next) =>
        TypedBlock::LetValue(name, slot, ty, mutable, value, next);
    nominal_abi_binding: (name, slot, ty @ AggregateType::Abi(_), mutable, value, next) =>
        TypedBlock::LetValue(name, slot, ty, mutable, value, next);
    token_abi_binding: (name, slot, ty @ AggregateType::AnyToken(), false, value, next) =>
        TypedBlock::LetValue(name, slot, ty, false, value, next);
    concrete_token_binding: (name, slot, ty @ AggregateType::ConcreteToken(_), false, value, next) =>
        TypedBlock::LetValue(name, slot, ty, false, value, next);
}

#[k::function(partial, internal)]
pub fn TypedLocalValue(slot: k::Term<Int>, ty: k::Term<ValueType>) -> k::Term<TypedExpression>;

#[k::function(partial, internal)]
pub fn TypedArgumentValue(slot: k::Term<Int>, ty: k::Term<ValueType>) -> k::Term<TypedExpression>;

k::equations! {
    for TypedLocalValue;
    unit_local: (slot, ty @ AggregateType::Unit()) => TypedExpr::ValueLocal(slot, ty);
    resource_local: (slot, AggregateType::Resource(declaration)) => TypedExpr::ResourceLocal(slot, declaration);
    record_local: (slot, ty @ AggregateType::Record(_)) => TypedExpr::ValueLocal(slot, ty);
    tuple_local: (slot, AggregateType::Tuple(members)) => TypedExpr::ValueLocal(slot, AggregateType::Tuple(members));
    enum_local: (slot, ty @ AggregateType::Enum(_, _)) => TypedExpr::ValueLocal(slot, ty);
    erased_utxo_local: (slot, ty @ AggregateType::AnyUtxo()) => TypedExpr::ValueLocal(slot, ty);
    nominal_abi_local: (slot, ty @ AggregateType::Abi(_)) => TypedExpr::ValueLocal(slot, ty);
    token_abi_local: (slot, ty @ AggregateType::AnyToken()) => TypedExpr::ValueLocal(slot, ty);
    concrete_token_local: (slot, ty @ AggregateType::ConcreteToken(_)) => TypedExpr::ValueLocal(slot, ty);
}

#[k::function(partial, internal)]
pub fn NumberMatchLocals(arms: k::Term<ArmPlan>, slot: k::Term<Int>, locals: k::Term<Map<Int, Int>>) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberMatchLocals;
    #[k::requires(!HasCatchAllArm(arms))]
    variant_subject: (arms @ PlannedArm::Variant(_, _, _, _, _, _), _, locals) => NumberArms(arms, locals);
    #[k::equation(owise)]
    scalar_subject: (arms, slot, locals) => NumberArms(arms, map::update(locals, slot, map::size(locals)));
}

#[k::function(total, internal)]
pub fn HasCatchAllArm(arms: k::Term<ArmPlan>) -> k::Term<Bool>;

k::equations! {
    for HasCatchAllArm;
    first_enum_arm: (PlannedArm::Variant(_, _, _, _, _, rest)) => HasCatchAllArm(rest);
    first_scalar_arm: (PlannedArm::Literal(_, _, rest)) => HasCatchAllArm(rest);
    first_product_arm: (PlannedArm::Product(_, _, rest)) => HasCatchAllArm(rest);
    found_catch_all: (PlannedArm::CatchAll(_, _)) => true;
    #[k::equation(owise)]
    no_catch_all: (_) => false;
}

#[k::function(partial, internal)]
pub fn NumberArms(arms: k::Term<ArmPlan>, locals: k::Term<Map<Int, Int>>) -> k::Term<Map<Int, Int>>;

#[k::function(partial, internal)]
pub fn NumberVariantBindings(
    bindings: k::Term<List<PlannedVariantBinding>>, locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

#[k::function(partial, internal)]
pub fn TypedVariantArms(
    arms: k::Term<ArmPlan>, types: k::Term<Substitution>, locals: k::Term<BodySlots>,
) -> k::Term<List<TypedVariantArm>>;

#[k::function(partial, internal)]
pub fn TypedVariantBindings(
    bindings: k::Term<List<PlannedVariantBinding>>, types: k::Term<Substitution>, locals: k::Term<BodySlots>,
) -> k::Term<List<TypedVariantBinding>>;

k::equations! {
    for NumberArms;
    number_variant_case: (PlannedArm::Variant(_, _, _, bindings, body, rest), locals) =>
        NumberArms(rest, NumberLocals(body, NumberVariantBindings(bindings, locals)));
    number_literal_case: (PlannedArm::Literal(_, body, rest), locals) => NumberArms(rest, NumberLocals(body, locals));
    number_product_case: (PlannedArm::Product(_, body, rest), locals) => NumberArms(rest, NumberLocals(body, locals));
    number_binding_case: (PlannedArm::CatchAll(body, rest), locals) => NumberArms(rest, NumberLocals(body, locals));
    done_numbering_arms: (PlannedArm::End(), locals) => locals;
}

k::equations! {
    for NumberVariantBindings;
    number_pattern_field: ([FieldSlot::Field(_, slot, _), rest @ ..], locals) =>
        NumberVariantBindings(rest, map::update(locals, slot, map::size(locals)));
    number_nested_pattern_fields: ([FieldSlot::Nested(_, _, _, _, children), rest @ ..], locals) =>
        NumberVariantBindings(rest, NumberVariantBindings(children, locals));
    done_numbering_fields: ([], locals) => locals;
}

k::equations! {
    for TypedVariantArms;
    typed_case: (PlannedArm::Variant(_, _, index, bindings, body, rest), types, locals) =>
        list::concat(list::item(VariantArm::Case(index, TypedVariantBindings(bindings, types, locals), TypedBlockOf(body, types, locals))),
            TypedVariantArms(rest, types, locals));
    typed_default: (PlannedArm::CatchAll(body, PlannedArm::End()), types, locals) => list::item(VariantArm::Default(TypedBlockOf(body, types, locals)));
    done_typing_arms: (PlannedArm::End(), _, _) => [];
}

k::equations! {
    for TypedVariantBindings;
    typed_pattern_field: ([FieldSlot::Field(index, slot, ty), rest @ ..], types, locals) =>
        list::concat(list::item(VariantBinding::Field(index, LocalSlot(locals, slot), Resolved(ty, types))),
            TypedVariantBindings(rest, types, locals));
    typed_nested_variant_pattern: ([FieldSlot::Nested(index, ty, tag, _, children), rest @ ..], types, locals) =>
        list::concat(list::item(VariantBinding::NestedVariant(index, Resolved(ty, types), tag, TypedVariantBindings(children, types, locals))),
            TypedVariantBindings(rest, types, locals));
    done_typing_fields: ([], _, _) => [];
}

k::equations! {
    for TypedArgumentValue;
    resource_argument: (slot, AggregateType::Resource(declaration)) => TypedExpr::ResourceArgument(slot, declaration);
    record_argument: (slot, ty @ AggregateType::Record(_)) => TypedExpr::ValueArgument(slot, ty);
    enum_argument: (slot, ty @ AggregateType::Enum(_, _)) => TypedExpr::ValueArgument(slot, ty);
    tuple_argument: (slot, AggregateType::Tuple(members)) => TypedExpr::ValueArgument(slot, AggregateType::Tuple(members));
    erased_utxo_argument: (slot, ty @ AggregateType::AnyUtxo()) => TypedExpr::ValueArgument(slot, ty);
    nominal_abi_argument: (slot, ty @ AggregateType::Abi(_)) => TypedExpr::ValueArgument(slot, ty);
    token_abi_argument: (slot, ty @ AggregateType::AnyToken()) => TypedExpr::ValueArgument(slot, ty);
    concrete_token_argument: (slot, ty @ AggregateType::ConcreteToken(_)) => TypedExpr::ValueArgument(slot, ty);
}

#[k::equation]
fn scalar_local_value(
    slot: Int,
    ty: PrimitiveType,
    k::term![TypedLocalValue(slot, ty)]: k::Term<TypedExpression>,
) -> k::Term<TypedExpression> {
    TypedExpr::Local(slot, ty)
}

#[k::equation]
fn scalar_argument_value(
    slot: Int,
    ty: PrimitiveType,
    k::term![TypedArgumentValue(slot, ty)]: k::Term<TypedExpression>,
) -> k::Term<TypedExpression> {
    TypedExpr::Argument(slot, ty)
}

#[k::function(partial, internal)]
pub fn TypedArguments(
    values: k::Term<List<Plan>>,
    index: k::Term<Int>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<List<TypedExpression>>;

k::equations! {
    for TypedArguments;
    #[k::requires(index < list::size(values))]
    typed_argument: (values, index, types, locals) =>
        list::concat(list::item(TypedValueOf(list::get(values, index), types, locals)),
            TypedArguments(values, index + 1, types, locals));
    #[k::requires(index == list::size(values))]
    no_more_arguments: (values, index, _, _) => [];
}

k::sorts! { CheckedBody; CheckedBodyReport; }

#[k::constructors(sort = CheckedBody, result = k::KResult, internal)]
pub enum BodyCheck {
    #[k::syntax("#readyTypedBody({result}, {body})")]
    Ready {
        result: CheckedResult,
        body: TypedBody,
    },
    #[k::syntax("#rejectedTypedBody({reason})")]
    Rejected { reason: crate::types::CheckProblem },
    #[k::syntax("#unsupportedTypedBody({reason})")]
    Unsupported { reason: string::String },
}

#[k::function(partial, internal)]
pub fn CheckBody(
    body: k::Term<Body>,
    result: k::Term<ValueType>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedBody> {
    CheckBodyIn(body, result, bindings, crate::plan::Mode::Ordinary())
}

#[k::function(partial, internal)]
pub fn CheckMethodBody(
    body: k::Term<Body>, result: k::Term<ValueType>, bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CheckedBody> {
    CheckBodyIn(body, result, bindings, crate::plan::Mode::Method())
}

#[k::function(partial, internal)]
pub fn CheckBodyIn(
    body: k::Term<Body>, result: k::Term<ValueType>, bindings: k::Term<Map<BindingName, Binding>>,
    mode: k::Term<crate::plan::BodyMode>,
) -> k::Term<CheckedBody> {
    CheckedBodyResult(CheckBodyReportIn(body, result, bindings, mode))
}

#[k::function(partial, internal)]
pub fn SolveBody(result: k::Term<ValueType>, plan: k::Term<Plan>) -> k::Term<CheckedBody> {
    SealBody(result, plan, Collect(plan, Empty()))
}

#[k::function(partial, internal)]
pub fn SealBody(
    result: k::Term<ValueType>,
    plan: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<CheckedBody>;

#[k::function(partial, internal)]
pub fn PublishBody(
    result: k::Term<ValueType>,
    plan: k::Term<Plan>,
    types: k::Term<Substitution>,
    validity: k::Term<PlanValidity>,
    captures: k::Term<Map<Int, List<CaptureUse>>>,
) -> k::Term<CheckedBody>;

k::equations! {
    for SealBody;
    constraint_rejection: (_, _, Solved::Error(reason, _)) => BodyCheck::Rejected(reason);
    validate_resolved_plan: (result, plan, Solved::Yes(types, crate::types::Progress::Body(_, _, captures))) =>
        PublishBody(result, plan, types, Validate(plan, types), captures);
}

k::equations! {
    for PublishBody;
    #[k::requires(SupportsResult(result))]
    publish_valid_body: (result, plan, types, Validity::Ready(), captures) =>
        BodyCheck::Ready(AsResult(result), TypedBlockOf(plan, types,
            Slots::Frame(NumberLocals(plan, map::empty()), 0, 0, [], captures)));
    #[k::requires(!SupportsResult(result))]
    unrepresentable_result: (result, _, _, Validity::Ready(), _) => BodyCheck::Unsupported("return-type");
    reject_invalid_body: (_, _, _, Validity::Invalid(reason), _) => BodyCheck::Rejected(reason);
    capture_runtime_undefined: (_, _, _, Validity::CaptureRequired(), _) => BodyCheck::Unsupported("handler-capture");
    missing_artifact_form: (_, _, _, Validity::Unsupported(), _) => BodyCheck::Unsupported("body-form");
}

#[k::function(partial, internal)]
pub fn NumberCallValue(
    value: k::Term<Plan>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberCallValue;
    call_result_slot: (Pending::CallValue(_, _, _, site), locals) =>
        map::update(locals, site, map::size(locals));
    coerced_value_slot: (Pending::ResourceCoercion(value, _, _), locals) => NumberCallValue(value, locals);
    #[k::equation(owise)]
    ordinary_value_slot: (value, locals) => NumberValueBlocks(value, locals);
}

// Expression-local body slots share the callable's allocation. Plain nested
// expressions cannot allocate the separate call-result statement temporary.
#[k::function(partial, internal)]
pub fn NumberValueBlocks(value: k::Term<Plan>, locals: k::Term<Map<Int, Int>>) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberValueBlocks;
    use Pending::*;
    number_nested_scoped_value: (BlockValue(body, _), locals) => NumberLocals(body, locals);
    number_nested_grouping: (Group(value), locals) => NumberValueBlocks(value, locals);
    number_nested_resource_coercion: (ResourceCoercion(value, _, _), locals) => NumberValueBlocks(value, locals);
    number_nested_member: (FieldRead(receiver, _, _, _), locals) => NumberValueBlocks(receiver, locals);
    number_nested_disclosure: (Disclosed(_, value), locals) => NumberValueBlocks(value, locals);
    number_nested_public_value: (PublicValue(value), locals) => NumberValueBlocks(value, locals);
    number_nested_integer_negation: (Negation(_, _, operand), locals) => NumberValueBlocks(operand, locals);
    number_nested_boolean_negation: (BooleanNot(operand, _), locals) => NumberValueBlocks(operand, locals);
    number_nested_arithmetic: (Arithmetic(_, _, _, left, right), locals) =>
        NumberValueBlocks(right, NumberValueBlocks(left, locals));
    number_nested_equality: (Equality(_, _, left, right), locals) =>
        NumberValueBlocks(right, NumberValueBlocks(left, locals));
    number_nested_ordering: (Ordering(_, _, _, left, right), locals) =>
        NumberValueBlocks(right, NumberValueBlocks(left, locals));
    number_nested_conditional: (ConditionalValue(condition, yes, no, _), locals) =>
        NumberValueBlocks(no, NumberValueBlocks(yes, NumberValueBlocks(condition, locals)));
    number_nested_joined: (JoinValues(condition, yes, no, _, _, ty, _), locals) =>
        NumberValueBlocks(ConditionalValue(condition, yes, no, ty), locals);
    number_nested_invocation: (Invoke(_, arguments, _, _), locals) => NumberValueListBlocks(arguments, locals);
    number_nested_method: (Method(receiver, _, arguments, _, _), locals) =>
        NumberValueListBlocks(arguments, NumberValueBlocks(receiver, locals));
    number_deferred_method: (DeferredMethod(receiver, _, _, _, arguments, _), locals) =>
        NumberMethodArgumentBlocks(arguments, NumberValueBlocks(receiver, locals));
    number_nested_event: (Emit(_, arguments, _), locals) => NumberValueListBlocks(arguments, locals);
    number_nested_effect: (Raise(_, arguments, _, _), locals) => NumberValueListBlocks(arguments, locals);
    number_nested_record: (Record(fields, _, _), locals) => NumberValueListBlocks(fields, locals);
    number_nested_variant: (Variant(_, fields, _, _, _), locals) => NumberValueListBlocks(fields, locals);
    number_nested_tuple: (Tuple(members, _), locals) => NumberProductValueBlocks(members, locals);
    #[k::equation(owise)]
    number_nested_remaining_value: (_, locals) => locals;
}

#[k::function(partial)]
fn NumberMethodArgumentBlocks(
    args: k::Term<List<MethodArgument>>, locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberMethodArgumentBlocks;
    next_argument: ([PreparedMethodArgument::Value(_, value), rest @ ..], locals) =>
        NumberMethodArgumentBlocks(rest, NumberValueBlocks(value, locals));
    complete: ([], locals) => locals;
}

#[k::function(partial, internal)]
pub fn NumberValueListBlocks(values: k::Term<List<Plan>>, locals: k::Term<Map<Int, Int>>) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberValueListBlocks;
    number_nested_argument: ([value, rest @ ..], locals) =>
        NumberValueListBlocks(rest, NumberValueBlocks(value, locals));
    number_no_nested_argument: ([], locals) => locals;
}

#[k::function(partial, internal)]
pub fn NumberProductValueBlocks(
    members: k::Term<ProductPlan>, locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberProductValueBlocks;
    number_nested_product_member: (PlannedMembers::Member(_, value, rest), locals) =>
        NumberProductValueBlocks(rest, NumberValueBlocks(value, locals));
    number_nested_end: (PlannedMembers::End(), locals) => locals;
}

#[k::function(partial, internal)]
pub fn BeforeCallValue(
    value: k::Term<Plan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
    next: k::Term<TypedBody>,
) -> k::Term<TypedBody>;

k::equations! {
    for BeforeCallValue;
    call_before_use: (Pending::CallValue(callee, ty, _, site), types, locals, next) =>
        TypedBlock::Call(callee, [], AsResult(Resolved(ty, types)), LocalSlot(locals, site), next);
    before_coerced_value: (Pending::ResourceCoercion(value, _, _), types, locals, next) =>
        BeforeCallValue(value, types, locals, next);
    #[k::equation(owise)]
    ordinary_value: (_, _, _, next) => next;
}

#[k::function(partial, internal)]
pub fn CallResultValue(ty: k::Term<ValueType>, slot: k::Term<Int>) -> k::Term<TypedExpression>;

k::equations! {
    for CallResultValue;
    call_returned_unit: (AggregateType::Unit(), _) => TypedExpr::Unit();
    call_returned_tuple: (AggregateType::Tuple(members), slot) => TypedExpr::ValueLocal(slot, AggregateType::Tuple(members));
    call_returned_record: (ty @ AggregateType::Record(_), slot) => TypedExpr::ValueLocal(slot, ty);
    call_returned_utxo: (AggregateType::Resource(declaration), slot) => TypedExpr::ResourceLocal(slot, declaration);
    call_returned_erased_utxo: (ty @ AggregateType::AnyUtxo(), slot) => TypedExpr::ValueLocal(slot, ty);
    call_returned_nominal_abi: (ty @ AggregateType::Abi(_), slot) => TypedExpr::ValueLocal(slot, ty);
}

#[k::equation]
fn call_returned_scalar(
    ty: PrimitiveType,
    slot: Int,
    k::term![CallResultValue(ty, slot)]: k::Term<TypedExpression>,
) -> k::Term<TypedExpression> {
    TypedExpr::Local(slot, ty)
}

#[k::constructors(sort = CheckedBodyReport, result = k::KResult, internal)]
pub enum BodyReport {
    #[k::syntax("#bodyReport({result}, {warnings})")]
    Checked { result: CheckedBody, warnings: List<crate::types::BodyWarning> },
}

#[k::function(total, internal)]
pub fn CheckedBodyResult(report: k::Term<CheckedBodyReport>) -> k::Term<CheckedBody>;

k::equations! {
    for CheckedBodyResult;
    report_result: (BodyReport::Checked(result, _)) => result;
}

#[k::function(partial, internal)]
pub fn CheckBodyReportIn(
    body: k::Term<Body>, result: k::Term<ValueType>, bindings: k::Term<Map<BindingName, Binding>>,
    mode: k::Term<crate::plan::BodyMode>,
) -> k::Term<CheckedBodyReport> {
    SolveBodyReport(result, PlanBody(body, Destination::Returns(result, mode), Lexical::Scope(bindings, set::empty()), 1))
}

#[k::function(partial, internal)]
pub fn CheckBracedBodyReportIn(
    body: k::Term<BracedBlock>, result: k::Term<ValueType>, bindings: k::Term<Map<BindingName, Binding>>,
    mode: k::Term<crate::plan::BodyMode>,
) -> k::Term<CheckedBodyReport>;

k::equations! {
    for CheckBracedBodyReportIn;
    nonempty_callable_body: (BracedBlockSyntax::Block(body), result, bindings, mode) =>
        CheckBodyReportIn(body, result, bindings, mode);
    empty_callable_body: (BracedBlockSyntax::EmptyBlock(), result, _, mode) =>
        SolveBodyReport(result, EmptyTail(Destination::Returns(result, mode)));
}

#[k::function(partial, internal)]
pub fn SolveBodyReport(result: k::Term<ValueType>, plan: k::Term<Plan>) -> k::Term<CheckedBodyReport> {
    ReportBody(result, plan, Collect(plan, Empty()))
}

#[k::function(partial, internal)]
pub fn ReportBody(
    result: k::Term<ValueType>, plan: k::Term<Plan>, solution: k::Term<Solution>,
) -> k::Term<CheckedBodyReport>;

k::equations! {
    for ReportBody;
    success_warnings: (result, plan, solution @ Solved::Yes(_, crate::types::Progress::Body(_, warnings, _))) =>
        BodyReport::Checked(SealBody(result, plan, solution), warnings);
    rejection_warnings: (_, _, Solved::Error(reason, crate::types::Progress::Body(_, warnings, _))) =>
        BodyReport::Checked(BodyCheck::Rejected(reason), warnings);
}
