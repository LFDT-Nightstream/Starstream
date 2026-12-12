//! Construct the shared artifact from statically validated plans.

use crate::capture::{BodySlots, CaptureSlot, CaptureUse, LocalSlot, Slots};
use crate::control::{ArmPlan, BlockResult, PlannedArm, WithVariantFallback};
use crate::effects::TypedHandlers;
use crate::invoke::{
    MethodArgument, MethodReceiver, PreparedMethodArgument, ResolveDeferredMethod,
};
use crate::names::IdentifierText;
use crate::plan::{
    Binding, BindingName, BindingPlace, CheckedFunctionSignature, Collect, Destination, EmptyTail,
    Lexical, Pending, Plan, PlanBody,
};
use crate::product::{
    ApplyBindingSteps, BindingStep, ExtractProductTests, PatternSteps, PlannedMembers, ProductPlan,
    ProductTest, ProductTests,
};
use crate::record::{RecordSelection, SelectRecordField, SelectedField};
use crate::types::{
    Empty, Expected, IsResourceUpcast, Resolved, Solution, Solved, Substitution, TypeRef,
};
use crate::validate::{PlanValidity, SupportsResult, Validate, Validity};
use crate::variants::{FieldSlot, PlannedVariantBinding, VariantPayloadSteps};
use k::builtin::{Bool, Int, List, Map, list, map, set, string};
use starstream_syntax::{Body, BracedBlock, BracedBlockSyntax, PrimitiveType, Type};
use starstream_typed_ast::aggregate::{
    Arm as VariantArm, Binding as VariantBinding, TypedVariantArm, TypedVariantBinding,
};
use starstream_typed_ast::call::Origin;
use starstream_typed_ast::value_type::{AggregateType, Signature, ValueType};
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
    concrete_token_result: (AggregateType::ConcreteToken(declaration)) => ResultType::ConcreteToken(declaration);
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
    number_checked_remainder: (Pending::CheckRemainder(ret, rest), locals) =>
        NumberLocals(rest, NumberLocals(ret, locals));
    number_binding: (Pending::Binding(_, slot, _, _, value, next), locals) =>
        NumberLocals(next, NumberCallValue(value, map::update(locals, slot, map::size(locals))));
    number_after_capture_write: (Pending::CapturedWrite(_, _, _, value, next), locals) => NumberLocals(next, NumberCallValue(value, locals));
    number_after_assignment: (Pending::Write(_, _, _, _, value, next), locals) => NumberLocals(next, NumberCallValue(value, locals));
    number_lexical_scope: (Pending::LexicalScope(_, _, next), locals) => NumberLocals(next, locals);
    number_pattern_slot: (Pending::Initialize(slot, value, next), locals) =>
        NumberLocals(next, NumberCallValue(value, map::update(locals, slot, map::size(locals))));
    number_after_pattern_shape: (Pending::CheckBindingType(_, _, next), locals) => NumberLocals(next, locals);
    number_after_variant_pattern_shape: (Pending::CheckVariantPatternType(_, _, _, next), locals) => NumberLocals(next, locals);
    number_after_record_irrefutability: (Pending::CheckIrrefutableRecord(_, _, _, next), locals) => NumberLocals(next, locals);
    number_after_pattern_literal: (Pending::CheckBindingLiteral(_, next), locals) => NumberLocals(next, locals);
    number_after_yield: (Pending::Yield(_, next), locals) => NumberLocals(next, locals);
    number_after_storage_write: (Pending::StorageWrite(_, _, _, value, next), locals) => NumberLocals(next, NumberValueBlocks(value, locals));
    number_after_discard: (Pending::Discard(value, next), locals) => NumberLocals(next, NumberCallValue(value, locals));
    number_branches: (Pending::Branch(condition, yes, no, _), locals) =>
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
    number_variant_let_else: (Pending::VariantLetElse(_, value, success, fallback, _), locals) =>
        NumberArms(success, NumberLocals(fallback, NumberCallValue(value, locals)));
    number_irrefutable_fallback: (Pending::CheckIrrefutableFallback(_, next), locals) => NumberLocals(next, locals);
    number_product_let_else: (Pending::ProductLetElse(tests, success, fallback), locals) =>
        NumberLocals(success, NumberProductProbes(tests, NumberLocals(fallback, locals)));
    number_product_binding: (Pending::ProductBinding(tests, success), locals) =>
        NumberLocals(success, NumberProductProbes(tests, locals));
    number_variant_binding: (Pending::VariantBinding(_, value, success, _), locals) =>
        NumberArms(MaterializeVariantPayload(success), NumberCallValue(value, locals));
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
    captured_assignment: (Pending::CapturedWrite(place, _, _, value, next), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::AssignCapture(CaptureSlot(locals, place),
            TypedValueOf(value, types, locals), TypedBlockOf(next, types, locals)));
    erase_lexical_scope: (Pending::LexicalScope(_, _, next), types, locals) => TypedBlockOf(next, types, locals);
    pattern_initialization: (Pending::Initialize(slot, value, next), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Assign(LocalSlot(locals, slot), TypedValueOf(value, types, locals), TypedBlockOf(next, types, locals)));
    solved_pattern_shape: (Pending::CheckBindingType(_, _, next), types, locals) => TypedBlockOf(next, types, locals);
    solved_variant_pattern_shape: (Pending::CheckVariantPatternType(_, _, _, next), types, locals) => TypedBlockOf(next, types, locals);
    solved_record_irrefutability: (Pending::CheckIrrefutableRecord(_, _, _, next), types, locals) => TypedBlockOf(next, types, locals);
    solved_pattern_literal: (Pending::CheckBindingLiteral(_, next), types, locals) => TypedBlockOf(next, types, locals);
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
    checked_remainder: (Pending::CheckRemainder(ret, rest), types, locals) =>
        TypedBlock::UnreachableSuffix(TypedBlockOf(ret, types, locals), TypedBlockOf(rest, types, locals));
    tail: (Pending::Tail(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Tail(TypedValueOf(value, types, locals)));
    inferred_branch_tail: (Pending::InferredBranchTail(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Tail(TypedValueOf(value, types, locals)));
    joined_control: (Pending::ControlResult(body, _, _), types, locals) => TypedBlockOf(body, types, locals);
    handler_tail: (Pending::HandlerTail(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Tail(TypedValueOf(value, types, locals)));
    explicit_return: (Pending::Return(_, value), types, locals) =>
        BeforeCallValue(value, types, locals, TypedBlock::Return(TypedValueOf(value, types, locals)));
    conditional: (Pending::Branch(condition, yes, no, _), types, locals) =>
        TypedBlock::If(TypedValueOf(condition, types, locals), TypedBlockOf(yes, types, locals), TypedBlockOf(no, types, locals));
    optional_conditional: (Pending::NoElse(condition, yes, fallback), types, locals) =>
        TypedBlock::If(TypedValueOf(condition, types, locals), TypedBlockOf(yes, types, locals), TypedBlockOf(fallback, types, locals));
    followed_conditional: (Pending::BranchThen(Pending::Branch(condition, yes, no, _), next), types, locals) =>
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
    variant_let_else: (Pending::VariantLetElse(ty, value,
            success @ PlannedArm::Variant(_, _, _, fields, _, _, _), fallback, _), types, locals) =>
        BeforeCallValue(value, types, locals, PublishVariantLetElse(
            ExtractProductTests(VariantPayloadSteps(fields, BindingStep::End()), ProductTest::End()), Resolved(ty, types),
            TypedValueOf(value, types, locals), success, fallback, types, locals));
    irrefutable_fallback: (Pending::CheckIrrefutableFallback(_, next), types, locals) => TypedBlockOf(next, types, locals);
    product_let_else: (Pending::ProductLetElse(tests, success, fallback), types, locals) =>
        TypedBlock::If(TypedProductTests(tests, types, locals),
            TypedBlockOf(success, types, locals), TypedBlockOf(fallback, types, locals));
    product_binding: (Pending::ProductBinding(tests, success), types, locals) =>
        TypedBlock::Discard(TypedProductTests(tests, types, locals), TypedBlockOf(success, types, locals));
    variant_binding: (Pending::VariantBinding(ty, value, success, _), types, locals) =>
        BeforeCallValue(value, types, locals, PublishVariantBinding(Resolved(ty, types),
            TypedValueOf(value, types, locals), MaterializeVariantPayload(success), types, locals));
}

#[k::function(partial)]
fn PublishVariantLetElse(
    tests: k::Term<ProductTests>,
    ty: k::Term<ValueType>,
    subject: k::Term<TypedExpression>,
    arm: k::Term<ArmPlan>,
    fallback: k::Term<Plan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

k::equations! {
    for PublishVariantLetElse;
    only_tag_tests: (ProductTest::End(), ty, subject, arm, fallback, types, locals) =>
        PublishVariantBinding(ty, subject, WithVariantFallback(arm, fallback), types, locals);
    // The match computes a Boolean in the same activation as the success body.
    // A missed tag or literal shares one fallback and one set of yield sites.
    #[k::equation(owise)]
    tag_and_payload_tests: (tests, AggregateType::Enum(_, _), subject,
            PlannedArm::Variant(_, _, index, fields, next, PlannedArm::End(), _), fallback, types, locals) =>
        TypedBlock::If(TypedVariantProbe(subject, index, fields, tests, types, locals),
            TypedBlockOf(next, types, locals), TypedBlockOf(fallback, types, locals));
}

#[k::function(partial)]
fn TypedVariantProbe(
    subject: k::Term<TypedExpression>,
    tag: k::Term<Int>,
    fields: k::Term<List<PlannedVariantBinding>>,
    tests: k::Term<ProductTests>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedExpression> {
    TypedExpr::Block(
        TypedBlock::MatchVariants(
            subject,
            [
                VariantArm::Case(
                    tag,
                    TypedVariantBindings(fields, types, locals),
                    TypedBlock::Tail(TypedProductTests(tests, types, locals)),
                ),
                VariantArm::Default(TypedBlock::Tail(TypedExpr::Boolean(false))),
            ],
        ),
        Type::Bool(),
    )
}

#[k::function(partial)]
fn MaterializeVariantPayload(arm: k::Term<ArmPlan>) -> k::Term<ArmPlan>;

k::equations! {
    for MaterializeVariantPayload;
    bound_payload: (PlannedArm::Variant(subject, ty, tag, fields, next, rest, subject_error)) =>
        PlannedArm::Variant(subject, ty, tag, fields,
            ApplyBindingSteps(VariantPayloadSteps(fields, BindingStep::End()), next), rest, subject_error);
}

#[k::function(partial, internal)]
pub fn PublishVariantBinding(
    ty: k::Term<ValueType>,
    subject: k::Term<TypedExpression>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

k::equations! {
    for PublishVariantBinding;
    #[k::requires(HasVariantPayloadTests(arm))]
    checked_payload_binding: (AggregateType::Enum(_, _), subject,
            arm @ PlannedArm::Variant(_, _, _, _, _, PlannedArm::End(), _), types, locals) =>
        TypedVariantDecisions(subject, arm, types, locals);
    #[k::equation(owise)]
    branch_by_variant: (AggregateType::Enum(_, _), subject, arms, types, locals) =>
        TypedBlock::MatchVariants(subject, TypedVariantArms(arms, types, locals));
}

#[k::function(partial, internal)]
pub fn TypedMatch(
    ty: k::Term<ValueType>,
    subject_slot: k::Term<Int>,
    subject: k::Term<TypedExpression>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

k::equations! {
    for TypedMatch;
    enum_match: (ty @ AggregateType::Enum(_, _), slot, subject, arms, types, locals) =>
        TypedEnumMatch(HasVariantPayloadTests(arms), HasCatchAllArm(arms), ty, slot, subject, arms, types, locals);
    record_match_decisions: (ty @ AggregateType::Record(_), slot, subject, arms, types, locals) =>
        TypedBlock::Assign(LocalSlot(locals, slot), subject,
            TypedConditionalArms(TypedLocalValue(LocalSlot(locals, slot), ty), RecordDecisionArms(arms), types, locals));
    #[k::equation(owise)]
    conditional_match: (ty, slot, subject, arms, types, locals) =>
        TypedBlock::Assign(LocalSlot(locals, slot), subject,
            TypedConditionalArms(TypedLocalValue(LocalSlot(locals, slot), ty), arms, types, locals));
}

#[k::function(partial)]
fn RecordDecisionArms(arms: k::Term<ArmPlan>) -> k::Term<ArmPlan>;

k::equations! {
    for RecordDecisionArms;
    record_field_decision: (PlannedArm::Record(_, _, _, crate::record_coverage::RecordTests::Case(tests, _), body, rest)) =>
        PlannedArm::Product(tests, body, RecordDecisionArms(rest));
    // Record coverage can accept a later row with an alternate written name.
    // At runtime the earlier wildcard still consumes the subject.
    record_wildcard_decision: (PlannedArm::CatchAll(body, _)) =>
        PlannedArm::CatchAll(body, PlannedArm::End());
    record_decisions_finished: (PlannedArm::End()) => PlannedArm::End();
}

#[k::function(partial)]
fn TypedEnumMatch(
    tested_payload: k::Term<Bool>,
    catch_all: k::Term<Bool>,
    ty: k::Term<ValueType>,
    slot: k::Term<Int>,
    subject: k::Term<TypedExpression>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

k::equations! {
    for TypedEnumMatch;
    variant_match: (false, false, _, _, subject, arms, types, locals) =>
        TypedBlock::MatchVariants(subject, TypedVariantArms(arms, types, locals));
    variant_match_with_default: (false, true, ty, slot, subject, arms, types, locals) =>
        TypedBlock::Assign(LocalSlot(locals, slot), subject,
            TypedBlock::MatchVariants(TypedLocalValue(LocalSlot(locals, slot), ty), TypedVariantArms(arms, types, locals)));
    variant_match_with_products: (true, _, ty, slot, subject, arms, types, locals) =>
        TypedBlock::Assign(LocalSlot(locals, slot), subject,
            TypedVariantDecisions(TypedLocalValue(LocalSlot(locals, slot), ty), arms, types, locals));
}

#[k::function(partial)]
fn TypedVariantDecisions(
    subject: k::Term<TypedExpression>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedBody>;

k::equations! {
    for TypedVariantDecisions;
    probe_in_source_order: (subject, PlannedArm::Variant(_, _, tag, fields, body, rest, _), types, locals) =>
        TypedBlock::If(TypedVariantProbe(subject, tag, fields,
            ExtractProductTests(VariantPayloadSteps(fields, BindingStep::End()), ProductTest::End()), types, locals),
            TypedBlockOf(body, types, locals), TypedVariantDecisions(subject, rest, types, locals));
    // An out-of-signature nested record row can follow a useful catchall.
    // The catchall still chooses its body for every remaining runtime value.
    default_arm: (_, PlannedArm::CatchAll(body, _), types, locals) => TypedBlockOf(body, types, locals);
    // A checked match exhausts the subject domain. Each probe also binds its payload slots.
    exhausted_decisions: (_, PlannedArm::End(), _, _) => TypedBlock::Tail(TypedExpr::Error());
}

#[k::function(partial, internal)]
pub fn TypedConditionalArms(
    subject: k::Term<TypedExpression>,
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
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
    tests: k::Term<ProductTests>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedExpression>;

#[k::function(partial)]
fn TypedProductCondition(
    condition: k::Term<TypedExpression>,
    rest: k::Term<ProductTests>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<TypedExpression>;

k::equations! {
    for TypedProductTests;
    compare_field_value: (ProductTest::Boolean(place, ty, expected, rest), types, locals) =>
        TypedProductCondition(
            TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(),
                TypedValueOf(Pending::Reference(place, ty, ty), types, locals), TypedExpr::Boolean(expected)),
            rest, types, locals);
    compare_integer_field: (ProductTest::Integer(place, ty, literal, rest), types, locals) =>
        TypedProductCondition(
            TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(),
                TypedValueOf(Pending::Reference(place, ty, ty), types, locals), TypedValueOf(literal, types, locals)),
            rest, types, locals);
    probe_variant_field: (ProductTest::Variant(place, ty, tag, _, fields, rest), types, locals) =>
        TypedProductCondition(TypedVariantProbe(TypedValueOf(Pending::Reference(place, ty, ty), types, locals), tag, fields,
            ExtractProductTests(VariantPayloadSteps(fields, BindingStep::End()), ProductTest::End()), types, locals),
            rest, types, locals);
    no_field_tests: (ProductTest::End(), _, _) => TypedExpr::Boolean(true);
}

k::equations! {
    for TypedProductCondition;
    final_field_test: (condition, ProductTest::End(), _, _) => condition;
    #[k::equation(owise)]
    remaining_field_tests: (condition, rest, types, locals) =>
        TypedExpr::If(condition, TypedProductTests(rest, types, locals), TypedExpr::Boolean(false), Type::Bool());
}

k::equations! {
    for TypedValueOf;
    #[cfg(typecheck_mode = "graph")]
    located_argument: (Pending::LocatedArgument(value, _, _, _), types, locals) => TypedValueOf(value, types, locals);
    scoped_value: (Pending::BlockValue(body, _), types, locals) =>
        TypedExpr::Block(TypedBlockOf(body, types, locals), Resolved(BlockResult(body), types));
    resource_coercion: (Pending::ResourceCoercion(value, actual, target), types, locals) =>
        TypedResourceCoercion(TypedValueOf(value, types, locals), Resolved(actual, types), target);
    record_literal: (Pending::Record(fields, actual, _), types, locals) =>
        TypedExpr::Record(TypedArguments(fields, 0, types, locals), Resolved(actual, types));
    record_field: (Pending::FieldRead(receiver, owner, name, _), types, locals) =>
        PublishRecordField(TypedValueOf(receiver, types, locals), SelectRecordField(Expected::Fixed(Resolved(owner, types)), name), types);
    tuple_literal: (Pending::Tuple(members, expected), types, locals) =>
        TypedExpr::Tuple(TypedTupleMembers(members, types, locals), Resolved(expected, types));
    variant_literal: (Pending::Variant(index, fields, actual, _, _), types, locals) =>
        TypedExpr::Variant(index, TypedArguments(fields, 0, types, locals), Resolved(actual, types));
    function_reference: (Pending::UncalledFunction(callee, parameters, result, _), types, _) =>
        TypedExpr::FunctionReference(callee, CheckedFunctionSignature(callee, parameters, result, types),
            Origin::Unlocated());
    invocation: (Pending::Invoke(callee, args, actual, _), types, locals) =>
        TypedExpr::Call(callee, TypedArguments(args, 0, types, locals), Resolved(actual, types), Origin::Unlocated());
    resolved_method_invocation: (plan @ Pending::DeferredMethod(_, _, _, _, _, _), types, locals) =>
        TypedValueOf(ResolveDeferredMethod(plan, types), types, locals);
    method_invocation: (Pending::Method(receiver, callee, args, actual, _), types, locals) =>
        TypedExpr::MethodCall(TypedValueOf(MethodReceiver(receiver), types, locals), callee, TypedArguments(args, 0, types, locals),
            Resolved(actual, types), Origin::Unlocated());
    abi_probe: (Pending::AbiProbe(receiver, _, abi, methods), types, locals) =>
        TypedExpr::HasAbi(TypedValueOf(receiver, types, locals), abi, methods);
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
    logical_value: (Pending::Logical(conjunction, _, _, left, right, _), types, locals) =>
        ShortCircuitExpression(conjunction, TypedValueOf(left, types, locals), TypedValueOf(right, types, locals));
    joined_values: (Pending::JoinValues(condition, yes, no, _, _, ty, _), types, locals) =>
        TypedValueOf(Pending::ConditionalValue(condition, yes, no, ty), types, locals);
    unit: (Pending::Unit(_), _, _) => TypedExpr::Unit();
    captured_data: (Pending::Reference(place @ BindingPlace::CaptureAt(_, _), ty, _), types, locals) =>
        TypedExpr::CaptureRead(CaptureSlot(locals, place), Resolved(ty, types));
    captured_mutable_data: (Pending::Reference(place @ BindingPlace::MutableAt(_, _), ty, _), types, locals) =>
        TypedExpr::CaptureRead(CaptureSlot(locals, place), Resolved(ty, types));
    lexical_source_local: (Pending::LexicalReference(place, _, site, _, expected), types, locals) =>
        TypedValueOf(Pending::Reference(place, Expected::Inferred(site), expected), types, locals);
    local: (Pending::Reference(BindingPlace::Local(slot), ty, _), types, locals) =>
        TypedLocalValue(LocalSlot(locals, slot), Resolved(ty, types));
    public_local: (Pending::Reference(BindingPlace::PublicLocal(slot), ty, _), types, locals) =>
        TypedLocalValue(LocalSlot(locals, slot), Resolved(ty, types));
    tuple_projection: (Pending::Reference(BindingPlace::Element(parent, parent_type, index), ty, _), types, locals) =>
        TypedExpr::TupleElement(TypedValueOf(Pending::Reference(parent, parent_type, parent_type), types, locals), index, Resolved(ty, types));
    record_projection: (Pending::Reference(BindingPlace::RecordElement(parent, parent_type, index), ty, _), types, locals) =>
        TypedExpr::RecordField(TypedValueOf(Pending::Reference(parent, parent_type, parent_type), types, locals), index, Resolved(ty, types));
    argument: (Pending::Reference(BindingPlace::Argument(slot), ty, _), types, _) =>
        TypedArgumentValue(slot, Resolved(ty, types));
    public_argument: (Pending::Reference(BindingPlace::PublicArgument(slot), ty, _), types, _) =>
        TypedArgumentValue(slot, Resolved(ty, types));
    storage: (Pending::Reference(BindingPlace::Storage(field), ty, _), types, _) =>
        TypedExpr::StorageRead(field, Resolved(ty, types));
    integer: (Pending::Number(value, ty), types, _) => TypedExpr::Integer(value, ScalarType(ty, types));
    signed_literal: (Pending::Negation(ty, _, Pending::Number(value, _), _), types, _) =>
        TypedExpr::Integer(0 - value, ScalarType(ty, types));
    #[k::equation(owise)]
    unary_minus: (Pending::Negation(ty, _, value, _), types, locals) =>
        TypedExpr::Negate(ScalarType(ty, types), TypedValueOf(value, types, locals));
    unary_not: (Pending::BooleanNot(value, _), types, locals) =>
        TypedExpr::If(TypedValueOf(value, types, locals), TypedExpr::Boolean(false), TypedExpr::Boolean(true), Type::Bool());
    boolean: (Pending::Boolean(value, _), _, _) => TypedExpr::Boolean(value);
    disclosure: (Pending::Disclosed(_, _, value), types, locals) =>
        TypedExpr::Disclose(TypedValueOf(value, types, locals));
    checked_public_value: (Pending::PublicValue(value), types, locals) => TypedValueOf(value, types, locals);
    checked_annotated_initializer: (Pending::AnnotatedInitializer(value), types, locals) => TypedValueOf(value, types, locals);
    grouping: (Pending::Group(value), types, locals) => TypedValueOf(value, types, locals);
    arithmetic: (Pending::Arithmetic(op, ty, _, _, lhs, rhs), types, locals) =>
        TypedExpr::Binary(op, ScalarType(ty, types), TypedValueOf(lhs, types, locals), TypedValueOf(rhs, types, locals));
    equality: (Pending::Equality(_, _, lhs, rhs), types, locals) =>
        TypedExpr::Binary(TypedOperation::Equal(), Type::Bool(), TypedValueOf(lhs, types, locals), TypedValueOf(rhs, types, locals));
    ordering: (Pending::Ordering(operator, _, operand_type, lhs, rhs), types, locals) =>
        TypedExpr::Binary(operator, ScalarType(operand_type, types), TypedValueOf(lhs, types, locals), TypedValueOf(rhs, types, locals));
}

#[k::function(partial, internal)]
pub fn PublishRecordField(
    receiver: k::Term<TypedExpression>,
    field: k::Term<RecordSelection>,
    types: k::Term<Substitution>,
) -> k::Term<TypedExpression>;

k::equations! {
    for PublishRecordField;
    checked_record_field: (receiver, SelectedField::Found(index, ty), types) =>
        TypedExpr::RecordField(receiver, index, Resolved(ty, types));
}

#[k::function(partial, internal)]
pub fn TypedTupleMembers(
    members: k::Term<ProductPlan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<List<TypedExpression>>;

k::equations! {
    for TypedTupleMembers;
    publish_tuple_member: (PlannedMembers::Member(_, value, rest), types, locals) =>
        list::concat(list::item(TypedValueOf(value, types, locals)), TypedTupleMembers(rest, types, locals));
    no_more_typed_tuple_members: (PlannedMembers::End(), _, _) => [];
}

#[k::function(total, internal)]
pub fn ShortCircuitExpression(
    conjunction: k::Term<Bool>,
    left: k::Term<TypedExpression>,
    right: k::Term<TypedExpression>,
) -> k::Term<TypedExpression> {
    if conjunction {
        TypedExpr::If(left, right, TypedExpr::Boolean(false), Type::Bool())
    } else {
        TypedExpr::If(left, TypedExpr::Boolean(true), right, Type::Bool())
    }
}

#[k::function(total, internal)]
pub fn TypedResourceCoercion(
    value: k::Term<TypedExpression>,
    actual: k::Term<ValueType>,
    target: k::Term<ValueType>,
) -> k::Term<TypedExpression> {
    if IsResourceUpcast(actual, target) {
        TypedExpr::ResourceUpcast(value, target)
    } else {
        value
    }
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
    function_binding: (name, slot, ty @ Signature::CallableSignature(_, _, _), false, value, next) =>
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
    function_local: (slot, ty @ Signature::CallableSignature(_, _, _)) => TypedExpr::ValueLocal(slot, ty);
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
pub fn NumberMatchLocals(
    arms: k::Term<ArmPlan>,
    slot: k::Term<Int>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberMatchLocals;
    variant_subject: (arms @ PlannedArm::Variant(_, _, _, _, _, _, _), slot, locals) =>
        NumberEnumMatchLocals(HasCatchAllArm(arms), arms, slot, locals);
    #[k::equation(owise)]
    scalar_subject: (arms, slot, locals) => NumberArms(arms, map::update(locals, slot, map::size(locals)));
}

#[k::function(partial)]
fn NumberEnumMatchLocals(
    has_catch_all: k::Term<Bool>,
    arms: k::Term<ArmPlan>,
    slot: k::Term<Int>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberEnumMatchLocals;
    save_enum_subject_for_catch_all: (true, arms, slot, locals) =>
        NumberArms(arms, map::update(locals, slot, map::size(locals)));
    check_enum_subject_for_payload: (false, arms, slot, locals) =>
        NumberEnumPayloadMatchLocals(HasVariantPayloadTests(arms), arms, slot, locals);
}

#[k::function(partial)]
fn NumberEnumPayloadMatchLocals(
    save_subject: k::Term<Bool>,
    arms: k::Term<ArmPlan>,
    slot: k::Term<Int>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberEnumPayloadMatchLocals;
    save_enum_subject_for_payload: (true, arms, slot, locals) =>
        NumberArms(arms, map::update(locals, slot, map::size(locals)));
    skip_enum_subject_slot: (false, arms, _, locals) => NumberArms(arms, locals);
}

#[k::function(partial)]
fn OrVariantPayloadTests(found: k::Term<Bool>, rest: k::Term<ArmPlan>) -> k::Term<Bool>;

k::equations! {
    for OrVariantPayloadTests;
    found_variant_payload_test: (true, _) => true;
    next_variant_payload_test: (false, rest) => HasVariantPayloadTests(rest);
}

#[k::function(partial)]
fn OrPayloadFieldTests(
    found: k::Term<Bool>,
    rest: k::Term<List<PlannedVariantBinding>>,
) -> k::Term<Bool>;

k::equations! {
    for OrPayloadFieldTests;
    found_payload_field_test: (true, _) => true;
    next_payload_field_test: (false, rest) => HasPayloadFieldTests(rest);
}

#[k::function(partial)]
fn HasVariantPayloadTests(arms: k::Term<ArmPlan>) -> k::Term<Bool>;

k::equations! {
    for HasVariantPayloadTests;
    any_variant_payload_test: (PlannedArm::Variant(_, _, _, fields, _, rest, _)) =>
        OrVariantPayloadTests(HasPayloadFieldTests(fields), rest);
    #[k::equation(owise)]
    no_variant_payload_tests: (_) => false;
}

#[k::function(partial)]
fn HasPayloadFieldTests(fields: k::Term<List<PlannedVariantBinding>>) -> k::Term<Bool>;

#[k::function(total)]
fn HasProjectedPayloadTest(steps: k::Term<PatternSteps>) -> k::Term<Bool>;

k::equations! {
    for HasPayloadFieldTests;
    projected_field_tests: ([FieldSlot::ProjectedProduct(_, _, _, steps), rest @ ..]) =>
        OrPayloadFieldTests(HasProjectedPayloadTest(steps), rest);
    projected_tuple_field_tests: ([FieldSlot::ProjectedTuple(_, _, _, _, steps), rest @ ..]) =>
        OrPayloadFieldTests(HasProjectedPayloadTest(steps), rest);
    projected_record_field_tests: ([FieldSlot::ProjectedRecord(_, _, _, _, _, steps), rest @ ..]) =>
        OrPayloadFieldTests(HasProjectedPayloadTest(steps), rest);
    nested_field_tests: ([FieldSlot::Nested(_, _, _, _, fields, _), rest @ ..]) =>
        OrPayloadFieldTests(HasPayloadFieldTests(fields), rest);
    boolean_field_test: ([FieldSlot::Boolean(_, _, _, _), _rest @ ..]) => true;
    integer_field_test: ([FieldSlot::Integer(_, _, _, _), _rest @ ..]) => true;
    untested_field: ([FieldSlot::Field(_, _, _), rest @ ..]) => HasPayloadFieldTests(rest);
    unit_field_has_no_test: ([FieldSlot::UnitConstraint(_, _), rest @ ..]) => HasPayloadFieldTests(rest);
    payload_tests_exhausted: ([]) => false;
}

k::equations! {
    for HasProjectedPayloadTest;
    projected_boolean_test: (BindingStep::TestBoolean(_, _, _, _)) => true;
    projected_integer_test: (BindingStep::TestInteger(_, _, _, _)) => true;
    projected_variant_test: (BindingStep::TestVariant(_, _, _, _, _, _)) => true;
    ignore_projected_copy: (BindingStep::Copy(_, _, _, rest)) => HasProjectedPayloadTest(rest);
    ignore_lexical_payload_slot: (BindingStep::LexicalSlot(_, _, rest)) => HasProjectedPayloadTest(rest);
    ignore_projected_constraint: (BindingStep::Check(_, _, rest)) => HasProjectedPayloadTest(rest);
    ignore_projected_variant_constraint: (BindingStep::CheckVariant(_, _, _, rest)) => HasProjectedPayloadTest(rest);
    ignore_projected_literal_constraint: (BindingStep::CheckLiteral(_, rest)) => HasProjectedPayloadTest(rest);
    projected_tests_exhausted: (BindingStep::End()) => false;
}

#[k::function(total, internal)]
pub fn HasCatchAllArm(arms: k::Term<ArmPlan>) -> k::Term<Bool>;

k::equations! {
    for HasCatchAllArm;
    first_enum_arm: (PlannedArm::Variant(_, _, _, _, _, rest, _)) => HasCatchAllArm(rest);
    found_catch_all: (PlannedArm::CatchAll(_, _)) => true;
    #[k::equation(owise)]
    no_catch_all: (_) => false;
}

#[k::function(partial, internal)]
pub fn NumberArms(arms: k::Term<ArmPlan>, locals: k::Term<Map<Int, Int>>)
-> k::Term<Map<Int, Int>>;

#[k::function(partial)]
fn NumberProductProbes(
    tests: k::Term<ProductTests>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberProductProbes;
    number_variant_probe: (ProductTest::Variant(_, _, _, _, fields, rest), locals) =>
        NumberProductProbes(rest, NumberProductProbes(
            ExtractProductTests(VariantPayloadSteps(fields, BindingStep::End()), ProductTest::End()),
            NumberVariantBindings(fields, locals)));
    skip_boolean_probe: (ProductTest::Boolean(_, _, _, rest), locals) => NumberProductProbes(rest, locals);
    skip_integer_probe: (ProductTest::Integer(_, _, _, rest), locals) => NumberProductProbes(rest, locals);
    product_probes_numbered: (ProductTest::End(), locals) => locals;
}

#[k::function(partial, internal)]
pub fn NumberVariantBindings(
    bindings: k::Term<List<PlannedVariantBinding>>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

#[k::function(partial, internal)]
pub fn TypedVariantArms(
    arms: k::Term<ArmPlan>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<List<TypedVariantArm>>;

#[k::function(partial, internal)]
pub fn TypedVariantBindings(
    bindings: k::Term<List<PlannedVariantBinding>>,
    types: k::Term<Substitution>,
    locals: k::Term<BodySlots>,
) -> k::Term<List<TypedVariantBinding>>;

k::equations! {
    for NumberArms;
    number_variant_case: (PlannedArm::Variant(_, _, _, bindings, body, rest, _), locals) =>
        NumberArms(rest, NumberLocals(body, NumberProductProbes(
            ExtractProductTests(VariantPayloadSteps(bindings, BindingStep::End()), ProductTest::End()),
            NumberVariantBindings(bindings, locals))));
    number_literal_case: (PlannedArm::Literal(_, body, rest), locals) => NumberArms(rest, NumberLocals(body, locals));
    number_product_case: (PlannedArm::Product(_, body, rest), locals) => NumberArms(rest, NumberLocals(body, locals));
    number_record_match_case: (PlannedArm::Record(_, _, _, _, body, rest), locals) => NumberArms(rest, NumberLocals(body, locals));
    number_binding_case: (PlannedArm::CatchAll(body, rest), locals) => NumberArms(rest, NumberLocals(body, locals));
    done_numbering_arms: (PlannedArm::End(), locals) => locals;
}

k::equations! {
    for NumberVariantBindings;
    number_pattern_field: ([FieldSlot::Field(_, slot, _), rest @ ..], locals) =>
        NumberVariantBindings(rest, map::update(locals, slot, map::size(locals)));
    number_boolean_operand: ([FieldSlot::Boolean(index, slot, ty, _), rest @ ..], locals) =>
        NumberVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), locals);
    number_integer_operand: ([FieldSlot::Integer(index, slot, ty, _), rest @ ..], locals) =>
        NumberVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), locals);
    number_product_operand: ([FieldSlot::ProjectedProduct(index, slot, ty, _), rest @ ..], locals) =>
        NumberVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), locals);
    number_projected_tuple_operand: ([FieldSlot::ProjectedTuple(index, slot, ty, _, _), rest @ ..], locals) =>
        NumberVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), locals);
    number_projected_record_operand: ([FieldSlot::ProjectedRecord(index, slot, ty, _, _, _), rest @ ..], locals) =>
        NumberVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), locals);
    number_nested_pattern_fields: ([FieldSlot::Nested(_, _, _, _, children, _), rest @ ..], locals) =>
        NumberVariantBindings(rest, NumberVariantBindings(children, locals));
    unit_field_has_no_slot: ([FieldSlot::UnitConstraint(_, _), rest @ ..], locals) => NumberVariantBindings(rest, locals);
    done_numbering_fields: ([], locals) => locals;
}

k::equations! {
    for TypedVariantArms;
    typed_case: (PlannedArm::Variant(_, _, index, bindings, body, rest, _), types, locals) =>
        list::concat(list::item(VariantArm::Case(index, TypedVariantBindings(bindings, types, locals), TypedBlockOf(body, types, locals))),
            TypedVariantArms(rest, types, locals));
    typed_default: (PlannedArm::CatchAll(body, _), types, locals) => list::item(VariantArm::Default(TypedBlockOf(body, types, locals)));
    done_typing_arms: (PlannedArm::End(), _, _) => [];
}

k::equations! {
    for TypedVariantBindings;
    typed_pattern_field: ([FieldSlot::Field(index, slot, ty), rest @ ..], types, locals) =>
        list::concat(list::item(VariantBinding::Field(index, LocalSlot(locals, slot), Resolved(ty, types))),
            TypedVariantBindings(rest, types, locals));
    typed_boolean_operand: ([FieldSlot::Boolean(index, slot, ty, _), rest @ ..], types, locals) =>
        TypedVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), types, locals);
    typed_integer_operand: ([FieldSlot::Integer(index, slot, ty, _), rest @ ..], types, locals) =>
        TypedVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), types, locals);
    typed_product_operand: ([FieldSlot::ProjectedProduct(index, slot, ty, _), rest @ ..], types, locals) =>
        TypedVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), types, locals);
    typed_projected_tuple_operand: ([FieldSlot::ProjectedTuple(index, slot, ty, _, _), rest @ ..], types, locals) =>
        TypedVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), types, locals);
    typed_projected_record_operand: ([FieldSlot::ProjectedRecord(index, slot, ty, _, _, _), rest @ ..], types, locals) =>
        TypedVariantBindings(list::concat(list::item(FieldSlot::Field(index, slot, ty)), rest), types, locals);
    typed_nested_variant_pattern: ([FieldSlot::Nested(index, ty, tag, _, children, _), rest @ ..], types, locals) =>
        list::concat(list::item(VariantBinding::NestedVariant(index, Resolved(ty, types), tag, TypedVariantBindings(children, types, locals))),
            TypedVariantBindings(rest, types, locals));
    static_unit_constraint: ([FieldSlot::UnitConstraint(_, _), rest @ ..], types, locals) =>
        TypedVariantBindings(rest, types, locals);
    done_typing_fields: ([], _, _) => [];
}

k::equations! {
    for TypedArgumentValue;
    unit_argument: (slot, ty @ AggregateType::Unit()) => TypedExpr::ValueArgument(slot, ty);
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
    validate_resolved_plan: (result, plan, Solved::Yes(types, crate::types::Progress::Body(_, _, captures, _))) =>
        PublishBody(result, plan, types, Validate(plan, types), captures);
}

k::equations! {
    for PublishBody;
    #[k::requires(SupportsResult(result))]
    publish_valid_body: (result, plan, types, Validity::Ready(), captures) =>
        BodyCheck::Ready(AsResult(result), TypedBlockOf(plan, types,
            Slots::Frame(NumberLocals(plan, map::empty()), 0, 0, [], captures)));
    reject_invalid_body: (_, _, _, Validity::Invalid(reason), _) => BodyCheck::Rejected(reason);
    reject_handler_capture: (_, _, _, Validity::CaptureRequired(), _) => BodyCheck::Rejected("handler-capture");
    lexical_carrier_unavailable: (_, _, _, Validity::LexicalCarrierRequired(), _) =>
        BodyCheck::Unsupported("polymorphic-lexical-carrier");
    enum_payload_record_coverage_unavailable: (_, _, _, Validity::EnumRecordCoverageRequired(), _) =>
        BodyCheck::Unsupported("enum-record-coverage-required");
    missing_artifact_form: (_, _, _, Validity::Unsupported(), _) => BodyCheck::Unsupported("body-form");
    #[k::equation(owise)]
    unrepresentable_result: (_, _, _, Validity::Ready(), _) => BodyCheck::Unsupported("return-type");
}

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for TypedValueOf;
    // Only a statement boundary materializes the call into a numbered result slot.
    #[k::requires(map::in_keys(site, slots))]
    returned_call_value: (Pending::CallValue(_, ty, _, site), types, Slots::Frame(slots, _, _, _, _)) =>
        CallResultValue(Resolved(ty, types), map::get(slots, site));
    #[k::requires(!map::in_keys(site, slots))]
    nested_standalone_call: (Pending::CallValue(callee, ty, _, site), types, Slots::Frame(slots, _, _, _, _)) =>
        TypedExpr::Call(callee, [], Resolved(ty, types), Origin::Unlocated());
}

#[k::function(partial, internal)]
pub fn NumberCallValue(
    value: k::Term<Plan>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for NumberCallValue;
    call_result_slot: (Pending::CallValue(_, _, _, site), locals) =>
        map::update(locals, site, map::size(locals));
}

k::equations! {
    for NumberCallValue;
    coerced_value_slot: (Pending::ResourceCoercion(value, _, _), locals) => NumberCallValue(value, locals);
    annotated_call_result_slot: (Pending::AnnotatedInitializer(value), locals) => NumberCallValue(value, locals);
    public_call_result_slot: (Pending::PublicValue(value), locals) => NumberCallValue(value, locals);
    #[k::equation(owise)]
    ordinary_value_slot: (value, locals) => NumberValueBlocks(value, locals);
}

// Expression-local body slots share the callable's allocation. Plain nested
// expressions cannot allocate the separate call-result statement temporary.
#[k::function(partial, internal)]
pub fn NumberValueBlocks(
    value: k::Term<Plan>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberValueBlocks;
    use Pending::*;
    number_nested_scoped_value: (BlockValue(body, _), locals) => NumberLocals(body, locals);
    number_nested_grouping: (Group(value), locals) => NumberValueBlocks(value, locals);
    #[cfg(typecheck_mode = "graph")]
    number_located_argument: (LocatedArgument(value, _, _, _), locals) => NumberValueBlocks(value, locals);
    number_nested_resource_coercion: (ResourceCoercion(value, _, _), locals) => NumberValueBlocks(value, locals);
    number_nested_member: (FieldRead(receiver, _, _, _), locals) => NumberValueBlocks(receiver, locals);
    number_nested_disclosure: (Disclosed(_, _, value), locals) => NumberValueBlocks(value, locals);
    number_nested_public_value: (PublicValue(value), locals) => NumberValueBlocks(value, locals);
    number_annotated_initializer: (AnnotatedInitializer(value), locals) => NumberValueBlocks(value, locals);
    number_nested_integer_negation: (Negation(_, _, operand, _), locals) => NumberValueBlocks(operand, locals);
    number_nested_boolean_negation: (BooleanNot(operand, _), locals) => NumberValueBlocks(operand, locals);
    number_nested_arithmetic: (Arithmetic(_, _, _, _, left, right), locals) =>
        NumberValueBlocks(right, NumberValueBlocks(left, locals));
    number_nested_equality: (Equality(_, _, left, right), locals) =>
        NumberValueBlocks(right, NumberValueBlocks(left, locals));
    number_nested_ordering: (Ordering(_, _, _, left, right), locals) =>
        NumberValueBlocks(right, NumberValueBlocks(left, locals));
    number_nested_logical: (Logical(_, _, _, left, right, _), locals) =>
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
    args: k::Term<List<MethodArgument>>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberMethodArgumentBlocks;
    next_argument: ([PreparedMethodArgument::Value(_, value), rest @ ..], locals) =>
        NumberMethodArgumentBlocks(rest, NumberValueBlocks(value, locals));
    complete: ([], locals) => locals;
}

#[k::function(partial, internal)]
pub fn NumberValueListBlocks(
    values: k::Term<List<Plan>>,
    locals: k::Term<Map<Int, Int>>,
) -> k::Term<Map<Int, Int>>;

k::equations! {
    for NumberValueListBlocks;
    number_nested_argument: ([value, rest @ ..], locals) =>
        NumberValueListBlocks(rest, NumberValueBlocks(value, locals));
    number_no_nested_argument: ([], locals) => locals;
}

#[k::function(partial, internal)]
pub fn NumberProductValueBlocks(
    members: k::Term<ProductPlan>,
    locals: k::Term<Map<Int, Int>>,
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

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for BeforeCallValue;
    call_before_use: (Pending::CallValue(callee, ty, _, site), types, locals, next) =>
        TypedBlock::Call(callee, [], AsResult(Resolved(ty, types)), LocalSlot(locals, site), next);
}

k::equations! {
    for BeforeCallValue;
    before_annotated_initializer: (Pending::AnnotatedInitializer(value), types, locals, next) =>
        BeforeCallValue(value, types, locals, next);
    before_public_initializer: (Pending::PublicValue(value), types, locals, next) =>
        BeforeCallValue(value, types, locals, next);
    before_coerced_value: (Pending::ResourceCoercion(value, _, _), types, locals, next) =>
        BeforeCallValue(value, types, locals, next);
    #[k::equation(owise)]
    ordinary_value: (_, _, _, next) => next;
}

#[cfg(not(typecheck_mode = "graph"))]
#[k::function(partial, internal)]
pub fn CallResultValue(ty: k::Term<ValueType>, slot: k::Term<Int>) -> k::Term<TypedExpression>;

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for CallResultValue;
    call_returned_unit: (AggregateType::Unit(), _) => TypedExpr::Unit();
    call_returned_tuple: (AggregateType::Tuple(members), slot) => TypedExpr::ValueLocal(slot, AggregateType::Tuple(members));
    call_returned_record: (ty @ AggregateType::Record(_), slot) => TypedExpr::ValueLocal(slot, ty);
    call_returned_utxo: (AggregateType::Resource(declaration), slot) => TypedExpr::ResourceLocal(slot, declaration);
    call_returned_erased_utxo: (ty @ AggregateType::AnyUtxo(), slot) => TypedExpr::ValueLocal(slot, ty);
    call_returned_nominal_abi: (ty @ AggregateType::Abi(_), slot) => TypedExpr::ValueLocal(slot, ty);
}

#[cfg(not(typecheck_mode = "graph"))]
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
    Checked {
        result: CheckedBody,
        warnings: List<crate::types::BodyWarning>,
    },
}

#[k::function(partial, internal)]
pub fn CheckBodyReportIn(
    body: k::Term<Body>,
    result: k::Term<ValueType>,
    bindings: k::Term<Map<BindingName, Binding>>,
    mode: k::Term<crate::plan::BodyMode>,
) -> k::Term<CheckedBodyReport> {
    SolveBodyReport(result, PlanCheckedBody(body, result, bindings, mode))
}

#[k::function(partial, internal)]
pub fn PlanCheckedBody(
    body: k::Term<Body>,
    result: k::Term<ValueType>,
    bindings: k::Term<Map<BindingName, Binding>>,
    mode: k::Term<crate::plan::BodyMode>,
) -> k::Term<Plan> {
    PlanBody(
        body,
        Destination::Returns(result, mode),
        Lexical::Scope(bindings, set::empty()),
        1,
    )
}

#[k::function(partial, internal)]
pub fn CheckBracedBodyReportIn(
    body: k::Term<BracedBlock>,
    result: k::Term<ValueType>,
    bindings: k::Term<Map<BindingName, Binding>>,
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
pub fn SolveBodyReport(
    result: k::Term<ValueType>,
    plan: k::Term<Plan>,
) -> k::Term<CheckedBodyReport> {
    ReportBody(result, plan, Collect(plan, Empty()))
}

#[k::function(partial, internal)]
pub fn ReportBody(
    result: k::Term<ValueType>,
    plan: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<CheckedBodyReport>;

k::equations! {
    for ReportBody;
    success_warnings: (result, plan, solution @ Solved::Yes(_, crate::types::Progress::Body(_, warnings, _, _))) =>
        BodyReport::Checked(SealBody(result, plan, solution), warnings);
    rejection_warnings: (_, _, Solved::Error(reason, crate::types::Progress::Body(_, warnings, _, _))) =>
        BodyReport::Checked(BodyCheck::Rejected(reason), warnings);
}
