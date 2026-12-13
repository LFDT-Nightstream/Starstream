//! Check branch bodies, scalar patterns and control effects.

use crate::abi::{NarrowAbiScope, ProbeAbi};
use crate::names::IdentifierText;
use crate::pattern_coverage::{
    Coverage, Discriminant, Path, PatternCoverage, PatternPath, PatternRegion, Region, Subtract,
    Test,
};
use crate::plan::{
    ApplyControlResult, Binding, BindingName, BindingPlace, BodyDestination, BoundName, Child,
    Collect, ConditionalContinuation, ConditionalRest, Destination, DiscardDestination, EmptyTail,
    InferBranchDestination, Lexical, Pending, Plan, PlanBody, PlanRadix, PlanScopedValue,
    PlanValue, Qualified, RequirePublic, Scope, ValueBindings, ValueScope, ValueScopeFor,
    WithError, WithValueBindings,
};
use crate::product::{
    ApplyBindingSteps, BindProduct, BindingState, BindingStep, ExtractProductTests, PatternContext,
    PatternMutable, PatternPublic, PatternState, PatternSteps, PlanBoundBody, PlanProductBinding,
    PrepareProductBinding, ProductPatternContext, ProductTest, ProductTests,
};
use crate::product_coverage::{ProductDiscriminants, SubtractProductTests};
use crate::record::{RecordSelection, SelectRecordField, SelectedField};
use crate::record_coverage::SolvedCoverageSubject;
use crate::schemes::FreeTypeRepresentatives;
use crate::types::{
    ClassifyMismatch, Equate, Expected, JoinControlTypes, PreludeShape, Problem, Resolved,
    Solution, Solved, Substitution, TypeRef, Types, Walk,
};
use crate::variants::{
    FieldSlot, PlanNamedVariantArm, PlanTupleVariantArm, PlanUnitVariantArm, PlannedVariantBinding,
    SelectVariant, Selected, TuplePatternFields, VariantPayloadSteps, VariantSelection,
};
use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set, string, token};
use starstream_syntax::pattern::{DestructuringPattern, Structure, StructuredBindingPattern};
use starstream_syntax::{
    ArmSyntax, ArmsSyntax, Body, BracedBlock, BracedBlockSyntax, ConditionalExpr,
    ConditionalSyntax, ElseBranches, MatchArm, MatchArms, Otherwise, RadixInteger, ScalarLiteral,
    ScalarPattern, ScopedName, SourceExpr, SourceIdentifier, TuplePattern, Type, UnitExpr,
};
use starstream_typed_ast::structural_type::StructuralType;
use starstream_typed_ast::value_type::{AggregateType, Representation};

#[k::function(total, internal)]
pub fn BracedContents(body: k::Term<BracedBlock>) -> k::Term<Body>;

k::equations! {
    for BracedContents;
    braced_statements: (BracedBlockSyntax::Block(body)) => body;
    empty_braced_body: (BracedBlockSyntax::EmptyBlock()) => starstream_syntax::UnitSyntax::Unit();
}

#[k::function(partial, internal)]
pub fn PlanConditionalBody(
    branch: k::Term<ConditionalExpr>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanConditionalBody;
    with_else: (ConditionalSyntax::Conditional(condition, yes, rest), result, visible, id) =>
        PlanConditional(condition, yes, rest, result, visible, id);
    without_else: (ConditionalSyntax::ConditionalWithoutElse(condition, yes), result, visible, id) =>
        Pending::NoElse(PlanValue(condition, Expected::Fixed(Type::Bool()), ValueScopeFor(visible, result), Child(id, 1)),
            PlanBody(BracedContents(yes), DiscardDestination(result), Lexical::Scope(visible, set::empty()), Child(id, 2)),
            EmptyTail(result));
    abi_branch: (ConditionalSyntax::ConditionalIs(name, abi, yes, rest), result, visible, id) =>
        ApplyConditionalResult(rest, result, Pending::Branch(ProbeAbi(name, abi, visible, Child(id, 1)),
            PlanBody(BracedContents(yes), InferBranchDestination(result),
                Lexical::Scope(NarrowAbiScope(name, abi, visible, id), set::empty()), Child(id, 2)),
            PlanElse(rest, InferBranchDestination(result), visible, Child(id, 3)), ElseContinuation(rest)));
    abi_branch_without_else: (ConditionalSyntax::ConditionalIsWithoutElse(name, abi, yes), result, visible, id) =>
        Pending::NoElse(ProbeAbi(name, abi, visible, Child(id, 1)),
            PlanBody(BracedContents(yes), DiscardDestination(result), Lexical::Scope(NarrowAbiScope(name, abi, visible, id), set::empty()), Child(id, 2)),
            EmptyTail(result));
}

#[k::function(partial, internal)]
pub fn PlanConditionalExpression(
    branch: k::Term<ConditionalExpr>,
    result: k::Term<TypeRef>,
    visible: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanElseValue(
    branch: k::Term<ElseBranches>,
    result: k::Term<TypeRef>,
    visible: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanBranchValue(
    body: k::Term<Body>,
    result: k::Term<TypeRef>,
    visible: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanConditionalExpression;
    both_values: (ConditionalSyntax::Conditional(condition, yes, rest), result, visible, id) =>
        Pending::JoinValues(
            PlanValue(condition, Expected::Fixed(Type::Bool()), visible, Child(id, 1)),
            PlanBranchValue(BracedContents(yes), Expected::Inferred(Child(id, 2)), visible, Child(id, 2)),
            PlanElseValue(rest, Expected::Inferred(Child(id, 3)), visible, Child(id, 3)),
            Expected::Inferred(Child(id, 2)), Expected::Inferred(Child(id, 3)), result, ElseContinuation(rest));
    missing_else_value: (ConditionalSyntax::ConditionalWithoutElse(condition, yes), result, visible, id) =>
        Pending::JoinValues(
            PlanValue(condition, Expected::Fixed(Type::Bool()), visible, Child(id, 1)),
            PlanBranchValue(BracedContents(yes), Expected::Inferred(Child(id, 2)), visible, Child(id, 2)),
            Pending::Unit(Expected::Fixed(AggregateType::Unit())),
            Expected::Inferred(Child(id, 2)), Expected::Fixed(AggregateType::Unit()), result, ConditionalContinuation::ImplicitElse());
    abi_branch_value: (ConditionalSyntax::ConditionalIs(name, abi, yes, rest), result, visible, id) =>
        Pending::JoinValues(ProbeAbi(name, abi, ValueBindings(visible), Child(id, 1)),
            PlanBranchValue(BracedContents(yes), Expected::Inferred(Child(id, 2)), WithValueBindings(visible, NarrowAbiScope(name, abi, ValueBindings(visible), id)), Child(id, 2)),
            PlanElseValue(rest, Expected::Inferred(Child(id, 3)), visible, Child(id, 3)),
            Expected::Inferred(Child(id, 2)), Expected::Inferred(Child(id, 3)), result, ElseContinuation(rest));
    abi_branch_value_without_else: (ConditionalSyntax::ConditionalIsWithoutElse(name, abi, yes), result, visible, id) =>
        Pending::JoinValues(ProbeAbi(name, abi, ValueBindings(visible), Child(id, 1)),
            PlanBranchValue(BracedContents(yes), Expected::Inferred(Child(id, 2)), WithValueBindings(visible, NarrowAbiScope(name, abi, ValueBindings(visible), id)), Child(id, 2)),
            Pending::Unit(Expected::Fixed(AggregateType::Unit())),
            Expected::Inferred(Child(id, 2)), Expected::Fixed(AggregateType::Unit()), result, ConditionalContinuation::ImplicitElse());
}

k::equations! {
    for PlanElseValue;
    final_else_value: (Otherwise::Else(body), result, visible, id) =>
        PlanBranchValue(BracedContents(body), result, visible, id);
    nested_else_value: (Otherwise::ElseIf(condition, yes, rest), result, visible, id) =>
        PlanConditionalExpression(ConditionalSyntax::Conditional(condition, yes, rest), result, visible, id);
    nested_else_value_without_else: (Otherwise::ElseIfWithoutElse(condition, yes), result, visible, id) =>
        PlanConditionalExpression(ConditionalSyntax::ConditionalWithoutElse(condition, yes), result, visible, id);
    nested_abi_else_value: (Otherwise::ElseIfIs(name, abi, yes, rest), result, visible, id) =>
        PlanConditionalExpression(ConditionalSyntax::ConditionalIs(name, abi, yes, rest), result, visible, id);
    nested_abi_else_value_without_else: (Otherwise::ElseIfIsWithoutElse(name, abi, yes), result, visible, id) =>
        PlanConditionalExpression(ConditionalSyntax::ConditionalIsWithoutElse(name, abi, yes), result, visible, id);
}

#[k::equation]
fn expression_branch(
    value: SourceExpr,
    result: TypeRef,
    visible: ValueScope,
    id: Int,
    k::term![PlanBranchValue(value, result, visible, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(value, result, visible, id)
}

k::equations! {
    for PlanBranchValue;
    #[k::equation(owise)]
    scoped_branch: (body, result, visible, id) => PlanScopedValue(body, result, visible, id);
}

#[k::function(partial, internal)]
pub fn PlanConditional(
    condition: k::Term<SourceExpr>,
    yes: k::Term<BracedBlock>,
    rest: k::Term<ElseBranches>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    ApplyConditionalResult(
        rest,
        result,
        Pending::Branch(
            PlanValue(
                condition,
                Expected::Fixed(Type::Bool()),
                ValueScopeFor(visible, result),
                Child(id, 1),
            ),
            PlanBody(
                BracedContents(yes),
                InferBranchDestination(result),
                Lexical::Scope(visible, set::empty()),
                Child(id, 2),
            ),
            PlanElse(rest, InferBranchDestination(result), visible, Child(id, 3)),
            ElseContinuation(rest),
        ),
    )
}

#[k::function(total)]
fn ElseContinuation(rest: k::Term<ElseBranches>) -> k::Term<ConditionalRest>;

k::equations! {
    for ElseContinuation;
    braced_else_continuation: (Otherwise::Else(_)) => ConditionalContinuation::BracedElse();
    #[k::equation(owise)]
    source_else_if_continuation: (_) => ConditionalContinuation::ElseIf();
}

#[k::function(total)]
fn HasFinalElse(rest: k::Term<ElseBranches>) -> k::Term<Bool>;

k::equations! {
    for HasFinalElse;
    final_else: (Otherwise::Else(_)) => true;
    nested_else_if: (Otherwise::ElseIf(_, _, rest)) => HasFinalElse(rest);
    nested_abi_else_if: (Otherwise::ElseIfIs(_, _, _, rest)) => HasFinalElse(rest);
    missing_final_else: (Otherwise::ElseIfWithoutElse(_, _)) => false;
    missing_final_abi_else: (Otherwise::ElseIfIsWithoutElse(_, _, _)) => false;
}

#[k::function(partial)]
fn ApplyConditionalResult(
    rest: k::Term<ElseBranches>,
    result: k::Term<BodyDestination>,
    block: k::Term<Plan>,
) -> k::Term<Plan>;

k::equations! {
    for ApplyConditionalResult;
    // Branch collection still checks explicit returns before constraining the
    // tail value. An incomplete chain falls through when no condition holds.
    #[k::requires(!HasFinalElse(rest) && !kequal::eq(ty, AggregateType::Unit()))]
    incomplete_function_tail: (rest, Destination::Returns(ty, _), block) =>
        Pending::ControlResult(block, ty, "missing-return");
    #[k::equation(owise)]
    ordinary_conditional_result: (_, destination, block) => ApplyControlResult(destination, block);
}

#[k::function(partial, internal)]
pub fn PlanElse(
    rest: k::Term<ElseBranches>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanElse;
    else_block: (Otherwise::Else(body), ty, visible, id) =>
        PlanBody(BracedContents(body), ty, Lexical::Scope(visible, set::empty()), id);
    else_if: (Otherwise::ElseIf(condition, yes, rest), ty, visible, id) =>
        PlanConditional(condition, yes, rest, ty, visible, id);
    else_if_without_else: (Otherwise::ElseIfWithoutElse(condition, yes), ty, visible, id) =>
        PlanConditionalBody(ConditionalSyntax::ConditionalWithoutElse(condition, yes), ty, visible, id);
    abi_else_if: (Otherwise::ElseIfIs(name, abi, yes, rest), ty, visible, id) =>
        PlanConditionalBody(ConditionalSyntax::ConditionalIs(name, abi, yes, rest), ty, visible, id);
    abi_else_if_without_else: (Otherwise::ElseIfIsWithoutElse(name, abi, yes), ty, visible, id) =>
        PlanConditionalBody(ConditionalSyntax::ConditionalIsWithoutElse(name, abi, yes), ty, visible, id);
}

#[k::function(partial, internal)]
pub fn PlanLetElse(
    pattern: k::Term<ScalarLiteral>,
    matched_type: k::Term<TypeRef>,
    value: k::Term<SourceExpr>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanLetElse;
    literal_let_else: (pattern, ty, value, fallback, next, result, scope @ Lexical::Scope(visible, _), id) =>
        PlanLiteralLetElse(pattern, ty, PlanValue(value, ty, ValueScopeFor(visible, result), Child(id, 1)),
            fallback, next, result, scope, id);
}

#[k::function(partial, internal)]
pub fn PlanLiteralLetElse(
    pattern: k::Term<ScalarLiteral>,
    ty: k::Term<TypeRef>,
    value: k::Term<Plan>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanLiteralLetElse;
    check_binding_paths: (pattern, ty, value, fallback, next, result, scope @ Lexical::Scope(visible, _), id) =>
        Pending::LetElse(value,
            PlanPatternLiteral(pattern, ty),
            PlanBody(next, result, scope, Child(id, 2)),
            PlanBody(BracedContents(fallback), DiscardDestination(result),
                Lexical::Scope(visible, set::empty()), Child(id, 3)));
}

#[k::function(partial, internal)]
pub fn PlanVariantLetElse(
    pattern: k::Term<DestructuringPattern>,
    value: k::Term<SourceExpr>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanVariantLetElse;
    inferred_pattern: (pattern, value, fallback, next, result, scope @ Lexical::Scope(visible, _), id) =>
        PlanDestructuringLetElse(pattern, Expected::Inferred(id), PatternContext::LetElse(false, false),
            PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, result), Child(id, 1)),
            fallback, next, result, scope, id);
}

#[k::function(partial, internal)]
pub fn PlanDestructuringLetElse(
    pattern: k::Term<DestructuringPattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<Plan>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanDestructuringLetElse;
    positional_variant: (pattern @ Structure::NamedTuplePattern(_, _), ty, context, value, fallback, next, result, scope, id) =>
        PlanVariantElse(ty, context, value, fallback, result, scope,
            PlanVariantContinuation(pattern, next, ty, MatchSubjectLayout(value, ty), result, scope,
                PatternContext::VariantLetElse(PatternMutable(context), PatternPublic(context)), Child(id, 2)), "enum-scrutinee-mismatch", id);
    empty_positional_variant: (pattern @ Structure::EmptyNamedTuplePattern(_), ty, context, value, fallback, next, result, scope, id) =>
        PlanVariantElse(ty, context, value, fallback, result, scope,
            PlanVariantContinuation(pattern, next, ty, ty, result, scope,
                PatternContext::VariantLetElse(PatternMutable(context), PatternPublic(context)), Child(id, 2)), "enum-scrutinee-mismatch", id);
    record_pattern: (pattern @ Structure::RecordPattern(name, _), ty, context,
            value, fallback, next, result, scope @ Lexical::Scope(visible, _), id) =>
        PlanRecordPatternLetElse(crate::record::RecordPatternType(name, visible),
            name, pattern, ty, context, value, fallback, next, result, scope, id);
    empty_record_pattern: (pattern @ Structure::EmptyRecordPattern(name), ty, context,
            value, fallback, next, result, scope @ Lexical::Scope(visible, _), id) =>
        PlanRecordPatternLetElse(crate::record::RecordPatternType(name, visible),
            name, pattern, ty, context, value, fallback, next, result, scope, id);
}

#[k::equation]
fn unit_variant_let_else(
    name: starstream_syntax::QualifiedName,
    ty: TypeRef,
    context: ProductPatternContext,
    value: Plan,
    fallback: BracedBlock,
    next: Body,
    result: BodyDestination,
    visible: Map,
    declared: Set,
    id: Int,
    k::term![PlanDestructuringLetElse(
        name,
        ty,
        context,
        value,
        fallback,
        next,
        result,
        Lexical::Scope(visible, declared),
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    let scope = Lexical::Scope(visible, declared);
    PlanVariantElse(
        ty,
        context,
        value,
        fallback,
        result,
        scope,
        PlanUnitVariantArm(
            SelectVariant(name, visible),
            next,
            ty,
            result,
            scope,
            Child(id, 2),
            PlannedArm::End(),
        ),
        "enum-scrutinee-mismatch",
        id,
    )
}

#[k::equation]
fn tuple_let_else(
    pattern: TuplePattern,
    ty: TypeRef,
    context: ProductPatternContext,
    value: Plan,
    fallback: BracedBlock,
    next: Body,
    result: BodyDestination,
    scope: Scope,
    id: Int,
    k::term![PlanDestructuringLetElse(
        pattern, ty, context, value, fallback, next, result, scope, id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanTupleLetElse(
        pattern, ty, context, value, fallback, next, result, scope, id,
    )
}

#[k::function(partial)]
fn PlanVariantElse(
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<Plan>,
    fallback: k::Term<BracedBlock>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    success: k::Term<ArmPlan>,
    subject_error: k::Term<string::String>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanVariantElse;
    evaluated_variant: (ty, context, value, fallback, result, Lexical::Scope(visible, _), success, subject_error, id) =>
        Pending::VariantLetElse(ty, RequirePublic(PatternPublic(context), value), success,
            PlanBody(BracedContents(fallback), DiscardDestination(result), Lexical::Scope(visible, set::empty()), Child(id, 3)), subject_error);
}

#[k::function(partial, internal)]
pub fn PlanTupleLetElse(
    pattern: k::Term<TuplePattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<Plan>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanTupleLetElse;
    evaluate_subject_once: (pattern, ty, context, value, fallback, next, result,
            scope @ Lexical::Scope(visible, _), id) =>
        Pending::Initialize(id, RequirePublic(PatternPublic(context), value),
            PlanTupleElseBody(PrepareTupleElseBinding(PrepareProductBinding(pattern, ty, context, scope, id, Child(id, 2)),
                pattern, ty, value, context, scope, id, Child(id, 2)), next,
                PlanBody(BracedContents(fallback), DiscardDestination(result),
                    Lexical::Scope(visible, set::empty()), Child(id, 4)), result, Child(id, 3)));
}

#[k::function(partial)]
fn PrepareTupleElseBinding(
    prepared: k::Term<PatternState>,
    pattern: k::Term<TuplePattern>,
    expected: k::Term<TypeRef>,
    initializer: k::Term<Plan>,
    context: k::Term<ProductPatternContext>,
    scope: k::Term<Scope>,
    slot: k::Term<Int>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

k::equations! {
    for PrepareTupleElseBinding;
    bind_closed_tuple_else_annotation: (BindingState::Unsupported(), pattern, Expected::Fixed(layout @ AggregateType::Tuple(_)),
            _, context, scope, slot, id) =>
        crate::variants::BindOrdinaryClosedTuple(pattern, layout, scope, context, slot, id);
    // Solve the initializer in isolation only to learn a closed layout. The
    // whole-body pass still owns its diagnostics and evaluates its constraints in place.
    infer_closed_tuple_else_layout: (BindingState::Unsupported(), pattern, expected @ Expected::Inferred(_),
            initializer, context, scope, slot, id) =>
        PrepareSolvedTupleElseBinding(Collect(initializer, crate::types::Empty()), pattern, expected, context, scope, slot, id);
    #[k::equation(owise)]
    existing_tuple_else_binding: (prepared, _, _, _, _, _, _, _) => prepared;
}

#[k::function(partial)]
fn PrepareSolvedTupleElseBinding(
    solved: k::Term<Solution>,
    pattern: k::Term<TuplePattern>,
    expected: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    scope: k::Term<Scope>,
    slot: k::Term<Int>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

k::equations! {
    for PrepareSolvedTupleElseBinding;
    #[k::requires(set::size(crate::schemes::FreeTypeRepresentatives(expected, types)) == 0)]
    solved_tuple_else_layout: (Solved::Yes(types, _), pattern, expected, context, scope, slot, id) =>
        crate::variants::BindOrdinaryClosedTuple(pattern, crate::types::Resolved(expected, types), scope, context, slot, id);
    #[k::equation(owise)]
    unknown_tuple_else_layout: (_, _, _, _, _, _, _) => BindingState::Unsupported();
}

#[k::function(partial)]
fn PlanTupleElseBody(
    state: k::Term<PatternState>,
    next: k::Term<Body>,
    fallback: k::Term<Plan>,
    result: k::Term<BodyDestination>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanProductElseTests(
    tests: k::Term<ProductTests>,
    success: k::Term<Plan>,
    fallback: k::Term<Plan>,
) -> k::Term<Plan>;

k::equations! {
    for PlanTupleElseBody;
    checked_tuple_pattern: (state @ BindingState::Ready(_, steps), next, fallback, result, id) =>
        PlanProductElseTests(ExtractProductTests(steps, ProductTest::End()), PlanBoundBody(state, next, result, id), fallback);
    #[k::equation(owise)]
    check_fallback_before_binding_error: (state, next, fallback, result, id) =>
        Pending::CheckIrrefutableFallback(fallback, PlanBoundBody(state, next, result, id));
}

k::equations! {
    for PlanProductElseTests;
    irrefutable_product_pattern: (ProductTest::End(), success, fallback) =>
        Pending::CheckIrrefutableFallback(fallback, success);
    #[k::equation(owise)]
    refutable_product_pattern: (tests, success, fallback) =>
        Pending::ProductLetElse(tests, success, fallback);
}

#[k::function(partial)]
fn PlanRecordPatternLetElse(
    shape: k::Term<crate::annotations::AnnotationResolution>,
    name: k::Term<ScopedName>,
    pattern: k::Term<StructuredBindingPattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<Plan>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanRecordPatternLetElse;
    ordinary_record_fallback: (crate::annotations::ResolvedAnnotation::Known(AggregateType::Record(fields)), _,
            pattern, ty, context, value, fallback, next, result, scope @ Lexical::Scope(visible, _), id) =>
        Pending::Initialize(id, RequirePublic(PatternPublic(context), value),
            crate::record::PlanRecordElseBody(fields, pattern, ty, context, next, result, scope, id,
                PlanBody(BracedContents(fallback), DiscardDestination(result), Lexical::Scope(visible, set::empty()), Child(id, 4))));
    #[k::equation(owise)]
    variant_record_fallback: (_, name, pattern, ty, context, value, fallback, next, result, scope @ Lexical::Scope(visible, _), id) =>
        PlanVariantElse(ty, context, value, fallback, result, scope,
            PlanNamedVariantArm(SelectVariant(name, visible), pattern, next, ty, result,
                scope, PatternContext::VariantLetElse(PatternMutable(context), PatternPublic(context)), Child(id, 2), PlannedArm::End()),
            "type-mismatch", id);
}

#[k::function(partial, internal)]
pub fn PlanDestructure(
    pattern: k::Term<DestructuringPattern>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::equation]
fn tuple_destructure(
    pattern: TuplePattern,
    context: ProductPatternContext,
    value: SourceExpr,
    next: Body,
    result: BodyDestination,
    scope: Scope,
    id: Int,
    k::term![PlanDestructure(
        pattern, context, value, next, result, scope, id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanProductBinding(
        pattern,
        Expected::Inferred(id),
        context,
        value,
        next,
        result,
        scope,
        id,
    )
}

k::equations! {
    for PlanDestructure;
    inferred_record_fields: (pattern @ Structure::RecordPattern(name, _), context, value, next, result,
            scope @ Lexical::Scope(visible, _), id) =>
        PlanNamedRecordBinding(name, pattern, Expected::Inferred(id), context,
            RequirePublic(PatternPublic(context), PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, result), Child(id, 1))),
            next, result, scope, id);
    inferred_empty_record: (pattern @ Structure::EmptyRecordPattern(name), context, value, next, result,
            scope @ Lexical::Scope(visible, _), id) =>
        PlanNamedRecordBinding(name, pattern, Expected::Inferred(id), context,
            RequirePublic(PatternPublic(context), PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, result), Child(id, 1))),
            next, result, scope, id);
    #[k::equation(owise)]
    scoped_destructure: (pattern, context, value, next, result, scope @ Lexical::Scope(visible, _), id) =>
        Pending::VariantBinding(Expected::Inferred(id),
            RequirePublic(PatternPublic(context), PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, result), Child(id, 1))),
            PlanVariantContinuation(pattern, next, Expected::Inferred(id), Expected::Inferred(id),
                result, scope, context, Child(id, 2)), "enum-scrutinee-mismatch");
}

#[k::function(partial, internal)]
pub fn PlanVariantContinuation(
    pattern: k::Term<DestructuringPattern>,
    next: k::Term<Body>,
    subject: k::Term<TypeRef>,
    layout: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    context: k::Term<ProductPatternContext>,
    id: k::Term<Int>,
) -> k::Term<ArmPlan>;

k::equations! {
    for PlanVariantContinuation;
    positional_variant_continuation: (Structure::NamedTuplePattern(name, fields), next, subject, layout, result,
            scope @ Lexical::Scope(visible, _), context, id) =>
        PlanTupleVariantArm(SelectVariant(name, visible), TuplePatternFields(fields), next, subject, layout,
            result, scope, context, id, PlannedArm::End());
    empty_variant_continuation: (Structure::EmptyNamedTuplePattern(name), next, subject, _, result,
            scope @ Lexical::Scope(visible, _), context, id) =>
        PlanTupleVariantArm(SelectVariant(name, visible), [], next, subject, subject, result, scope, context, id, PlannedArm::End());
}

#[k::equation]
fn bare_variant_continuation(
    name: starstream_syntax::QualifiedName,
    next: Body,
    subject: TypeRef,
    result: BodyDestination,
    visible: Map,
    declared: Set,
    id: Int,
    k::term![PlanVariantContinuation(
        name,
        next,
        subject,
        _,
        result,
        Lexical::Scope(visible, declared),
        _,
        id
    )]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlanUnitVariantArm(
        SelectVariant(name, visible),
        next,
        subject,
        result,
        Lexical::Scope(visible, declared),
        id,
        PlannedArm::End(),
    )
}

#[k::function(partial, internal)]
pub fn CollectVariantBinding(
    arm: k::Term<ArmPlan>,
    irrefutable: k::Term<Bool>,
    subject_error: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CollectVariantBinding;
    match_then_continue: (PlannedArm::Variant(subject, expected, _, _, next, _, _), false, subject_error, solution) =>
        Collect(next, ClassifyMismatch(solution, Equate(subject, expected, solution), subject_error));
    irrefutable_binding: (arm @ PlannedArm::Variant(subject, expected, _, fields, next, _, _), true, subject_error, solution) =>
        Collect(ApplyBindingSteps(VariantPayloadSteps(fields, BindingStep::End()),
            Pending::CheckIrrefutableVariant(
                ExtractProductTests(VariantPayloadSteps(fields, BindingStep::End()), ProductTest::End()),
                subject, arm, next)),
            ClassifyMismatch(solution, Equate(subject, expected, solution), subject_error));
    check_subject_before_payload_error: (PlannedArm::InvalidVariantPayload(subject, expected, reason, checks, _), _, subject_error, solution) =>
        Collect(ApplyBindingSteps(checks, Pending::Error(reason)),
            ClassifyMismatch(solution, Equate(subject, expected, solution), subject_error));
    invalid_variant_pattern: (PlannedArm::Invalid(reason), _, _, solution) => WithError(solution, reason);
    unsupported_let_else_variant: (PlannedArm::Unsupported(), _, _, solution) => solution;
}

#[k::function(partial, internal)]
pub fn RequireIrrefutableVariant(
    tests: k::Term<ProductTests>,
    subject: k::Term<TypeRef>,
    arm: k::Term<ArmPlan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for RequireIrrefutableVariant;
    earlier_pattern_error: (_, _, _, solution @ Solved::Error(_, _)) => solution;
    #[k::requires(HasProjectedRecordArm(arm))]
    projected_record_domain: (_, subject, arm, solution @ Solved::Yes(types, _)) =>
        CheckProjectedRecordCoverage(SolvedCoverageSubject(subject, types), arm, "refutable-let-pattern", solution);
    #[k::requires(!HasProjectedRecordArm(arm))]
    only_variant_tags: (ProductTest::End(), subject, arm, solution @ Solved::Yes(_, _)) =>
        CheckPatternCoverage(subject, arm, "refutable-let-pattern", solution);
    // A single Boolean or integer literal excludes at least one payload value.
    #[k::equation(owise)]
    refutable_payload_test: (_, _, _, solution) => WithError(solution, "refutable-let-pattern");
}

#[k::function(partial, internal)]
pub fn WithVariantFallback(arm: k::Term<ArmPlan>, fallback: k::Term<Plan>) -> k::Term<ArmPlan>;

k::equations! {
    for WithVariantFallback;
    fallback_cases: (PlannedArm::Variant(subject, ty, index, fields, next, PlannedArm::End(), subject_error), fallback) =>
        PlannedArm::Variant(subject, ty, index, fields, next, PlannedArm::CatchAll(fallback, PlannedArm::End()), subject_error);
}

#[k::function(partial, internal)]
pub fn CheckFallback(fallback: k::Term<Plan>, solution: k::Term<Solution>) -> k::Term<Solution> {
    RequireExit(Diverges(fallback), Collect(fallback, solution))
}

#[k::function(total, internal)]
pub fn RequireExit(diverges: k::Term<Bool>, solution: k::Term<Solution>) -> k::Term<Solution> {
    if diverges {
        solution
    } else {
        WithError(solution, "let-else-fallthrough")
    }
}

#[k::function(total, internal)]
pub fn Diverges(plan: k::Term<Plan>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn ArmsDiverge(arms: k::Term<ArmPlan>) -> k::Term<Bool>;

k::equations! {
    for Diverges;
    use Pending::*;
    always_returns: (Return(_, _)) => true;
    always_resumes: (Resume()) => true;
    always_traps: (Trap()) => true;
    returns_before_next: (CheckRemainder(_, _)) => true;
    control_result_exit: (ControlResult(body, _, _)) => Diverges(body);
    both_branches_exit: (Branch(_, yes, no, _)) => Diverges(yes) && Diverges(no);
    followed_branches: (BranchThen(branch, next)) => Diverges(branch) || Diverges(next);
    after_loop: (Loop(_, _, next)) => Diverges(next);
    after_captured_assignment: (CapturedWrite(_, _, _, _, next)) => Diverges(next);
    after_try: (Try(subject, _, next)) => Diverges(subject) || Diverges(next);
    all_arms_exit: (Match(_, _, _, arms)) => ArmsDiverge(arms);
    after_pattern_check: (CheckBindingType(_, _, next)) => Diverges(next);
    after_variant_pattern_check: (CheckVariantPatternType(_, _, _, next)) => Diverges(next);
    after_record_irrefutability: (CheckIrrefutableRecord(_, _, _, next)) => Diverges(next);
    after_pattern_literal_check: (CheckBindingLiteral(_, next)) => Diverges(next);
    after_suspension: (Yield(_, next)) => Diverges(next);
    after_discard: (Discard(_, next)) => Diverges(next);
    after_binding: (Binding(_, _, _, _, _, next)) => Diverges(next);
    after_storage_write: (StorageWrite(_, _, _, _, next)) => Diverges(next);
    after_write: (Write(_, _, _, _, _, next)) => Diverges(next);
    after_initialization: (Initialize(_, _, next)) => Diverges(next);
    after_lexical_scope: (LexicalScope(_, _, next)) => Diverges(next);
    after_let_else: (LetElse(_, _, next, fallback)) => Diverges(next) && Diverges(fallback);
    after_variant_let_else: (VariantLetElse(_, _, success, fallback, _)) => ArmsDiverge(success) && Diverges(fallback);
    after_product_binding: (ProductBinding(_, success)) => Diverges(success);
    after_product_let_else: (ProductLetElse(_, success, fallback)) => Diverges(success) && Diverges(fallback);
    after_irrefutable_fallback: (CheckIrrefutableFallback(_, next)) => Diverges(next);
    after_variant_binding: (VariantBinding(_, _, success, _)) => ArmsDiverge(success);
    #[k::equation(owise)]
    has_fallthrough: (_) => false;
}

k::equations! {
    for ArmsDiverge;
    all_variant_arms_exit: (PlannedArm::Variant(_, _, _, _, body, rest, _)) => Diverges(body) && ArmsDiverge(rest);
    all_literal_arms_exit: (PlannedArm::Literal(_, body, rest)) => Diverges(body) && ArmsDiverge(rest);
    all_product_arms_exit: (PlannedArm::Product(_, body, rest)) => Diverges(body) && ArmsDiverge(rest);
    all_record_arms_exit: (PlannedArm::Record(_, _, _, _, body, rest)) => Diverges(body) && ArmsDiverge(rest);
    all_catch_all_arms_exit: (PlannedArm::CatchAll(body, rest)) => Diverges(body) && ArmsDiverge(rest);
    after_last_arm: (PlannedArm::End()) => true;
    variant_pattern_error: (PlannedArm::Invalid(_)) => false;
    variant_payload_error: (PlannedArm::InvalidVariantPayload(_, _, _, _, _)) => false;
    unsupported_variant_pattern: (PlannedArm::Unsupported()) => false;
}

// An explicit return transfers control to the function caller. A block
// without a tail still has unit as its static expression type.
#[k::function(partial, internal)]
pub fn BlockResult(plan: k::Term<Plan>) -> k::Term<TypeRef> {
    TailResult(BlockTail(plan))
}

#[k::function(partial, internal)]
pub fn ScopedValueResult(plan: k::Term<Plan>, types: k::Term<Substitution>) -> k::Term<TypeRef> {
    ScopedTailResult(BlockTail(plan), types)
}

#[k::function(partial)]
fn ScopedTailResult(tail: k::Term<Plan>, types: k::Term<Substitution>) -> k::Term<TypeRef>;

#[k::function(total)]
fn LastMatchBody(arms: k::Term<ArmPlan>, last: k::Term<Plan>) -> k::Term<Plan>;

k::equations! {
    for ScopedTailResult;
    // Collection has checked compatibility. Native match inference keeps the
    // current arm's type, including names within structural payloads.
    named_match_value: (Pending::Match(_, _, _, arms), types @ Types::Substitution(bindings, _)) =>
        Walk(ScopedValueResult(LastMatchBody(arms, Pending::Unit(Expected::Fixed(AggregateType::Unit()))), types), bindings);
    #[k::equation(owise)]
    existing_scoped_tail_result: (tail, _) => TailResult(tail);
}

k::equations! {
    for LastMatchBody;
    last_enum_case_body: (PlannedArm::Variant(_, _, _, _, body, rest, _), _) => LastMatchBody(rest, body);
    last_record_case_body: (PlannedArm::Record(_, _, _, _, body, rest), _) => LastMatchBody(rest, body);
    last_product_case_body: (PlannedArm::Product(_, body, rest), _) => LastMatchBody(rest, body);
    last_literal_case_body: (PlannedArm::Literal(_, body, rest), _) => LastMatchBody(rest, body);
    last_default_case_body: (PlannedArm::CatchAll(body, rest), _) => LastMatchBody(rest, body);
    #[k::equation(owise)]
    finished_match_bodies: (_, last) => last;
}

#[k::function(total, internal)]
pub fn BlockTail(plan: k::Term<Plan>) -> k::Term<Plan>;

#[k::function(partial)]
fn TailResult(plan: k::Term<Plan>) -> k::Term<TypeRef>;

#[k::function(partial, internal)]
pub fn FirstArmResult(arms: k::Term<ArmPlan>) -> k::Term<TypeRef>;

k::equations! {
    for BlockTail;
    use Pending::*;
    contextual_control_tail: (ControlResult(body, _, _)) => BlockTail(body);
    after_return: (CheckRemainder(_, rest)) => BlockTail(rest);
    followed_branch_tail: (BranchThen(_, next)) => BlockTail(next);
    after_loop_tail: (Loop(_, _, next)) => BlockTail(next);
    after_yield_tail: (Yield(_, next)) => BlockTail(next);
    after_try_tail: (Try(_, _, next)) => BlockTail(next);
    discard_tail: (Discard(_, next)) => BlockTail(next);
    binding_tail: (Binding(_, _, _, _, _, next)) => BlockTail(next);
    storage_write_tail: (StorageWrite(_, _, _, _, next)) => BlockTail(next);
    capture_write_tail: (CapturedWrite(_, _, _, _, next)) => BlockTail(next);
    write_tail: (Write(_, _, _, _, _, next)) => BlockTail(next);
    initialized_local_tail: (Initialize(_, _, next)) => BlockTail(next);
    lexical_scope_tail: (LexicalScope(_, _, next)) => BlockTail(next);
    irrefutable_fallback_tail: (CheckIrrefutableFallback(_, next)) => BlockTail(next);
    product_binding_tail: (ProductBinding(_, next)) => BlockTail(next);
    product_let_else_tail: (ProductLetElse(_, next, _)) => BlockTail(next);
    pattern_check_tail: (CheckBindingType(_, _, next)) => BlockTail(next);
    variant_pattern_check_tail: (CheckVariantPatternType(_, _, _, next)) => BlockTail(next);
    record_irrefutability_tail: (CheckIrrefutableRecord(_, _, _, next)) => BlockTail(next);
    pattern_literal_check_tail: (CheckBindingLiteral(_, next)) => BlockTail(next);
    let_else_tail: (LetElse(_, _, next, _)) => BlockTail(next);
    #[k::equation(owise)]
    terminal_block_plan: (plan) => plan;
}

k::equations! {
    for TailResult;
    use Pending::*;
    value_tail: (Tail(ty, _)) => Expected::Fixed(ty);
    handler_value_tail: (HandlerTail(ty, _)) => Expected::Fixed(ty);
    inferred_tail: (UnusedTail(ty, _)) => ty;
    inferred_branch_tail: (InferredBranchTail(ty, _)) => ty;
    branch_tail: (Branch(_, yes, _, _)) => BlockResult(yes);
    optional_branch_tail: (NoElse(_, _, fallback)) => BlockResult(fallback);
    match_tail: (Match(_, _, _, arms)) => FirstArmResult(arms);
    variant_let_else_tail: (VariantLetElse(_, _, success, _, _)) => FirstArmResult(success);
    variant_binding_tail: (VariantBinding(_, _, success, _)) => FirstArmResult(success);
    #[k::equation(owise)]
    without_tail: (_) => Expected::Fixed(AggregateType::Unit());
}

k::equations! {
    for FirstArmResult;
    variant_arm_result: (PlannedArm::Variant(_, _, _, _, body, _, _)) => BlockResult(body);
    literal_arm_result: (PlannedArm::Literal(_, body, _)) => BlockResult(body);
    product_arm_result: (PlannedArm::Product(_, body, _)) => BlockResult(body);
    record_arm_result: (PlannedArm::Record(_, _, _, _, body, _)) => BlockResult(body);
    remaining_arm_result: (PlannedArm::CatchAll(body, _)) => BlockResult(body);
    empty_match_result: (PlannedArm::End()) => Expected::Fixed(AggregateType::Unit());
    invalid_arm_result: (PlannedArm::Invalid(_)) => Expected::Fixed(AggregateType::Unit());
    invalid_variant_payload_result: (PlannedArm::InvalidVariantPayload(_, _, _, _, _)) => Expected::Fixed(AggregateType::Unit());
    unsupported_arm_result: (PlannedArm::Unsupported()) => Expected::Fixed(AggregateType::Unit());
}

k::sorts! { ArmPlan; }

#[k::constructors(sort = ArmPlan, result = k::KResult, internal)]
pub enum PlannedArm {
    #[k::syntax("#armLiteral({literal}, {body}, {rest})")]
    Literal {
        literal: Plan,
        body: Plan,
        rest: ArmPlan,
    },
    #[k::syntax("#armCatchAll({body}, {rest})")]
    CatchAll { body: Plan, rest: ArmPlan },
    #[k::syntax("#armProduct({tests}, {body}, {rest})")]
    Product {
        tests: ProductTests,
        body: Plan,
        rest: ArmPlan,
    },
    #[k::syntax("#armRecord({subject}, {expected}, {written}, {tests}, {body}, {rest})")]
    Record {
        subject: TypeRef,
        expected: TypeRef,
        written: string::String,
        tests: crate::record_coverage::RecordMatchTests,
        body: Plan,
        rest: ArmPlan,
    },
    #[k::syntax(
        "#armVariant({subject}, {ty}, {index}, {bindings}, {body}, {rest}, {subject_error})"
    )]
    Variant {
        subject: TypeRef,
        ty: TypeRef,
        index: Int,
        bindings: List<PlannedVariantBinding>,
        body: Plan,
        rest: ArmPlan,
        subject_error: string::String,
    },
    #[k::syntax("#invalidMatchArm({reason})")]
    Invalid { reason: string::String },
    #[k::syntax(
        "#invalidVariantPayload({subject}, {expected}, {reason}, {checks}, {subject_error})"
    )]
    InvalidVariantPayload {
        subject: TypeRef,
        expected: TypeRef,
        reason: string::String,
        checks: PatternSteps,
        subject_error: string::String,
    },
    #[k::syntax("#unsupportedMatchArm")]
    Unsupported(),
    #[k::syntax("#endArms")]
    End(),
}

#[k::function(partial, internal)]
pub fn PlanMatchWithSubject(
    subject: k::Term<Plan>,
    arms: k::Term<MatchArms>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    let scrutinee = Expected::Inferred(id);
    Pending::Match(
        id,
        scrutinee,
        subject,
        PlanArms(
            arms,
            id,
            scrutinee,
            MatchSubjectLayout(subject, scrutinee),
            result,
            visible,
            Child(id, 2),
        ),
    )
}

// The hint gives pattern planning an available layout. The normal subject
// collection still checks the expression and then tests each arm's type.
#[k::function(total)]
fn MatchSubjectLayout(subject: k::Term<Plan>, inferred: k::Term<TypeRef>) -> k::Term<TypeRef>;

k::equations! {
    for MatchSubjectLayout;
    lexical_subject: (Pending::Reference(_, ty, _), _) => MatchPreludeLayout(ty);
    invoked_subject: (Pending::Invoke(_, _, actual, _), _) => MatchPreludeLayout(actual);
    record_literal_subject: (Pending::Record(_, actual, _), _) => MatchPreludeLayout(actual);
    projected_match_subject: (Pending::FieldRead(receiver, owner, name, _), inferred) =>
        MatchFieldLayout(SelectRecordField(MatchSubjectLayout(receiver, owner), name), inferred);
    grouped_match_subject: (Pending::Group(subject), inferred) => MatchSubjectLayout(subject, inferred);
    scoped_match_subject: (Pending::BlockValue(body, _), inferred) => MatchSubjectLayout(BlockTail(body), inferred);
    scoped_match_subject_tail: (Pending::InferredBranchTail(_, value), inferred) => MatchSubjectLayout(value, inferred);
    conditional_block_match_subject: (Pending::Branch(_, yes, no, _), inferred) =>
        CommonMatchSubjectLayout(MatchSubjectLayout(BlockTail(yes), inferred), MatchSubjectLayout(BlockTail(no), inferred), inferred);
    conditional_match_subject: (Pending::JoinValues(_, yes, no, _, _, _, _), inferred) =>
        CommonMatchSubjectLayout(MatchSubjectLayout(yes, inferred), MatchSubjectLayout(no, inferred), inferred);
    match_value_subject: (Pending::Match(_, _, _, arms), inferred) =>
        MatchArmsLayout(arms, inferred);
    #[k::equation(owise)]
    inferred_match_subject: (_, inferred) => inferred;
}

#[cfg(not(typecheck_mode = "graph"))]
k::equations! {
    for MatchSubjectLayout;
    zero_argument_call_subject: (Pending::CallValue(_, actual, _, _), _) => MatchPreludeLayout(actual);
}

#[k::function(total)]
fn MatchFieldLayout(
    field: k::Term<RecordSelection>,
    inferred: k::Term<TypeRef>,
) -> k::Term<TypeRef>;

k::equations! {
    for MatchFieldLayout;
    known_match_field_layout: (SelectedField::Found(_, ty), _) => MatchPreludeLayout(ty);
    unresolved_match_field_layout: (SelectedField::Invalid(_), inferred) => inferred;
}

#[k::function(total)]
fn MatchArmsLayout(arms: k::Term<ArmPlan>, inferred: k::Term<TypeRef>) -> k::Term<TypeRef>;

#[k::function(total)]
fn MatchArmLayout(
    body: k::Term<Plan>,
    rest: k::Term<ArmPlan>,
    inferred: k::Term<TypeRef>,
) -> k::Term<TypeRef>;

k::equations! {
    for MatchArmsLayout;
    literal_match_arm_layout: (PlannedArm::Literal(_, body, rest), inferred) => MatchArmLayout(body, rest, inferred);
    default_match_arm_layout: (PlannedArm::CatchAll(body, rest), inferred) => MatchArmLayout(body, rest, inferred);
    product_match_arm_layout: (PlannedArm::Product(_, body, rest), inferred) => MatchArmLayout(body, rest, inferred);
    record_match_arm_layout: (PlannedArm::Record(_, _, _, _, body, rest), inferred) => MatchArmLayout(body, rest, inferred);
    variant_match_arm_layout: (PlannedArm::Variant(_, _, _, _, body, rest, _), inferred) => MatchArmLayout(body, rest, inferred);
    #[k::equation(owise)]
    missing_match_arm_layout: (_, inferred) => inferred;
}

k::equations! {
    for MatchArmLayout;
    last_match_arm_layout: (body, PlannedArm::End(), inferred) => MatchSubjectLayout(BlockTail(body), inferred);
    // Planning needs the shared shape. ScopedTailResult selects the arm
    // whose record names survive after the bodies have been checked.
    #[k::equation(owise)]
    compare_match_arm_layout: (body, rest, inferred) =>
        CommonMatchSubjectLayout(MatchSubjectLayout(BlockTail(body), inferred), MatchArmsLayout(rest, inferred), inferred);
}

#[k::function(total)]
fn CommonMatchSubjectLayout(
    yes: k::Term<TypeRef>,
    no: k::Term<TypeRef>,
    inferred: k::Term<TypeRef>,
) -> k::Term<TypeRef>;

k::equations! {
    for CommonMatchSubjectLayout;
    same_match_subject_layout: (layout, layout, _) => layout;
    // Constraint collection equates the first branch with the result after
    // checking both branches. Keep that reference for planning when both
    // branch layouts are closed and structurally compatible.
    #[k::requires(!kequal::eq(yes, no))]
    #[k::requires(EquivalentClosedMatchLayouts(yes, no, Types::Substitution(map::empty(), set::empty())))]
    structural_match_subject_layout: (yes, no, _) => yes;
    #[k::equation(owise)]
    different_match_subject_layouts: (_, _, inferred) => inferred;
}

#[k::function(partial)]
fn EquivalentClosedMatchLayouts(
    yes: k::Term<TypeRef>,
    no: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<Bool> {
    if set::size(FreeTypeRepresentatives(yes, types)) == 0 {
        if set::size(FreeTypeRepresentatives(no, types)) == 0 {
            kequal::eq(
                StructuralType(Resolved(yes, types)),
                StructuralType(Resolved(no, types)),
            )
        } else {
            false
        }
    } else {
        false
    }
}

// Callable results can carry a closed executable layout without source
// annotation provenance. Only the two built-ins have a known structural scheme.
#[k::function(total, internal)]
pub fn MatchPreludeLayout(reference: k::Term<TypeRef>) -> k::Term<TypeRef>;

k::equations! {
    for MatchPreludeLayout;
    structural_option: (Expected::Fixed(layout @ AggregateType::Enum(Representation::Option(), _))) => PreludeShape(layout);
    structural_result: (Expected::Fixed(layout @ AggregateType::Enum(Representation::Result(), _))) => PreludeShape(layout);
    #[k::equation(owise)]
    existing_match_layout: (reference) => reference;
}

#[k::function(partial, internal)]
pub fn PlanArms(
    arms: k::Term<MatchArms>,
    slot: k::Term<Int>,
    scrutinee: k::Term<TypeRef>,
    layout: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanArm(
    arm: k::Term<MatchArm>,
    slot: k::Term<Int>,
    scrutinee: k::Term<TypeRef>,
    layout: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanPattern(
    pat: k::Term<ScalarPattern>,
    body: k::Term<Body>,
    slot: k::Term<Int>,
    scrutinee: k::Term<TypeRef>,
    layout: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanPatternLiteral(literal: k::Term<ScalarLiteral>, ty: k::Term<TypeRef>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanEmptyMatch(
    subject: k::Term<SourceExpr>,
    visible: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    EmptyMatchWithSubject(
        id,
        PlanValue(subject, Expected::Inferred(id), visible, Child(id, 1)),
    )
}

#[k::function(partial, internal)]
pub fn EmptyMatchWithSubject(id: k::Term<Int>, subject: k::Term<Plan>) -> k::Term<Plan>;

k::equations! {
    for EmptyMatchWithSubject;
    unsupported_subject: (_, Pending::Unsupported()) => Pending::Unsupported();
    grouped_subject: (id, Pending::Group(subject)) => EmptyMatchWithSubject(id, subject);
    #[k::equation(owise)]
    checked_subject: (id, subject) =>
        Pending::Match(id, Expected::Inferred(id), subject, PlannedArm::End());
}

k::equations! {
    for PlanArms;
    more_arms: (ArmsSyntax::More(arm, rest), slot, ty, layout, result, visible, id) =>
        PlanArm(arm, slot, ty, layout, result, visible, Child(id, 1),
            PlanArms(rest, slot, ty, layout, result, visible, Child(id, 2)));
    trailing_comma: (ArmsSyntax::Trailing(arm), slot, ty, layout, result, visible, id) =>
        PlanArm(arm, slot, ty, layout, result, visible, Child(id, 1), PlannedArm::End());
}

#[k::equation]
fn last_arm(
    arm: MatchArm,
    slot: Int,
    ty: TypeRef,
    layout: TypeRef,
    result: BodyDestination,
    visible: Map,
    id: Int,
    k::term![PlanArms(arm, slot, ty, layout, result, visible, id)]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlanArm(
        arm,
        slot,
        ty,
        layout,
        result,
        visible,
        Child(id, 1),
        PlannedArm::End(),
    )
}

k::equations! {
    for PlanArm;
    arm_body: (ArmSyntax::Arm(pat, body), slot, ty, layout, result, visible, id, rest) =>
        PlanPattern(pat, body, slot, ty, layout, result, visible, id, rest);
}

#[k::equation]
fn unit_variant_arm(
    name: starstream_syntax::QualifiedName,
    body: Body,
    ty: TypeRef,
    result: BodyDestination,
    visible: Map,
    id: Int,
    rest: ArmPlan,
    k::term![PlanPattern(name, body, _, ty, _, result, visible, id, rest)]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlanUnitVariantArm(
        SelectVariant(name, visible),
        body,
        ty,
        result,
        Lexical::Scope(visible, set::empty()),
        id,
        rest,
    )
}

#[k::equation]
fn tuple_binding_arm(
    pattern: TuplePattern,
    body: Body,
    slot: Int,
    ty: TypeRef,
    result: BodyDestination,
    visible: Map,
    id: Int,
    rest: ArmPlan,
    k::term![PlanPattern(
        pattern,
        body,
        slot,
        ty,
        _,
        result,
        visible,
        id,
        rest
    )]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    TupleBindingArm(
        BindProduct(
            pattern,
            ty,
            BindingPlace::Local(slot),
            PatternContext::Match(),
            BindingState::Ready(Lexical::Scope(visible, set::empty()), BindingStep::End()),
            Child(id, 1),
        ),
        body,
        result,
        Child(id, 2),
        rest,
    )
}

#[k::function(partial, internal)]
pub fn TupleBindingArm(
    binding: k::Term<PatternState>,
    body: k::Term<Body>,
    result: k::Term<BodyDestination>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

k::equations! {
    for TupleBindingArm;
    tuple_match_bindings: (binding @ BindingState::Ready(_, steps), body, result, id, rest) =>
        PlanTupleTests(ExtractProductTests(steps, ProductTest::End()), PlanBoundBody(binding, body, result, id), rest);
    rejected_tuple_bindings: (BindingState::Error(reason), _, _, _, _) => PlannedArm::Invalid(reason);
    unsupported_product_pattern: (BindingState::Unsupported(), _, _, _, _) => PlannedArm::Unsupported();
}

#[k::function(partial, internal)]
pub fn PlanTupleTests(
    tests: k::Term<ProductTests>,
    body: k::Term<Plan>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

k::equations! {
    for PlanTupleTests;
    all_elements_covered: (ProductTest::End(), body, rest) => PlannedArm::CatchAll(body, rest);
    test_tuple_elements: (tests @ ProductTest::Boolean(_, _, _, _), body, rest) => PlannedArm::Product(tests, body, rest);
}

k::equations! {
    for PlanPattern;
    named_structured_arm: (pattern @ Structure::RecordPattern(name, _), body, slot, ty, _, result, visible, id, rest) =>
        PlanNamedStructuredArm(crate::record::RecordPatternType(name, visible), name, pattern, body, slot, ty, result, visible, id, rest);
    empty_named_structured_arm: (pattern @ Structure::EmptyRecordPattern(name), body, slot, ty, _, result, visible, id, rest) =>
        PlanNamedStructuredArm(crate::record::RecordPatternType(name, visible), name, pattern, body, slot, ty, result, visible, id, rest);
    tuple_variant_arm: (starstream_syntax::pattern::Structure::NamedTuplePattern(name, fields),
            body, _, ty, layout, result, visible, id, rest) =>
        PlanTupleVariantArm(SelectVariant(name, visible), TuplePatternFields(fields), body, ty, layout, result,
            Lexical::Scope(visible, set::empty()), PatternContext::Match(), id, rest);
    empty_tuple_variant_arm: (starstream_syntax::pattern::Structure::EmptyNamedTuplePattern(name),
            body, _, ty, layout, result, visible, id, rest) =>
        PlanTupleVariantArm(SelectVariant(name, visible), [], body, ty, layout, result, Lexical::Scope(visible, set::empty()), PatternContext::Match(), id, rest);
}

#[k::function(partial)]
fn PlanNamedStructuredArm(
    declared: k::Term<crate::annotations::AnnotationResolution>,
    name: k::Term<ScopedName>,
    pattern: k::Term<StructuredBindingPattern>,
    body: k::Term<Body>,
    slot: k::Term<Int>,
    subject: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

k::equations! {
    for PlanNamedStructuredArm;
    ordinary_record_match_arm: (crate::annotations::ResolvedAnnotation::Known(AggregateType::Record(fields)),
            name, pattern, body, slot, subject, result, visible, id, rest) =>
        crate::record::PlanNamedRecordArm(fields, name, pattern, body, slot, subject, result,
            Lexical::Scope(visible, set::empty()), id, rest);
    #[k::equation(owise)]
    enum_record_match_arm: (_, name, pattern, body, _, subject, result, visible, id, rest) =>
        PlanNamedVariantArm(SelectVariant(name, visible), pattern, body, subject, result,
            Lexical::Scope(visible, set::empty()), PatternContext::Match(), id, rest);
}

// The parser delivers the underscore as a name token. Unlike a binding,
// it selects the arm without extending the lexical environment.
#[k::equation]
#[k::requires(string::eq(IdentifierText(name), "_"))]
fn wildcard_pattern(
    name: SourceIdentifier,
    body: Body,
    result: BodyDestination,
    visible: Map,
    id: Int,
    rest: ArmPlan,
    k::term![PlanPattern(name, body, _, _, _, result, visible, id, rest)]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlannedArm::CatchAll(
        PlanBody(body, result, Lexical::Scope(visible, set::empty()), id),
        rest,
    )
}

#[k::equation]
#[k::requires(!string::eq(IdentifierText(name), "_"))]
fn bind_subject(
    name: SourceIdentifier,
    body: Body,
    slot: Int,
    ty: TypeRef,
    result: BodyDestination,
    visible: Map,
    id: Int,
    rest: ArmPlan,
    k::term![PlanPattern(
        name,
        body,
        slot,
        ty,
        _,
        result,
        visible,
        id,
        rest
    )]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlannedArm::CatchAll(
        Pending::LexicalScope(
            slot,
            ty,
            PlanBody(
                body,
                result,
                Lexical::Scope(
                    map::update(
                        visible,
                        IdentifierText(name),
                        BoundName::Bound(BindingPlace::Local(slot), ty, false),
                    ),
                    set::empty(),
                ),
                id,
            ),
        ),
        rest,
    )
}

#[k::equation]
fn literal_pattern(
    pat: ScalarLiteral,
    body: Body,
    ty: TypeRef,
    result: BodyDestination,
    visible: Map,
    id: Int,
    rest: ArmPlan,
    k::term![PlanPattern(pat, body, _, ty, _, result, visible, id, rest)]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlannedArm::Literal(
        PlanPatternLiteral(pat, ty),
        PlanBody(body, result, Lexical::Scope(visible, set::empty()), id),
        rest,
    )
}

#[k::equation]
#[k::requires(value >= 0)]
fn decimal_pattern(
    value: Int,
    ty: TypeRef,
    k::term![PlanPatternLiteral(value, ty)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Number(value, ty)
}

#[k::equation]
#[k::requires(value < 0)]
fn signed_decimal_pattern(
    value: Int,
    k::term![PlanPatternLiteral(value, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Error("negative-pattern")
}

#[k::equation]
fn radix_pattern(
    token: RadixInteger,
    ty: TypeRef,
    k::term![PlanPatternLiteral(token, ty)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanRadix(token::to_string(token), ty)
}

#[k::equation]
fn boolean_pattern(
    value: Bool,
    ty: TypeRef,
    k::term![PlanPatternLiteral(value, ty)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Boolean(value, ty)
}

#[k::equation]
fn unit_pattern(
    unit: UnitExpr,
    ty: TypeRef,
    k::term![PlanPatternLiteral(unit, ty)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Unit(ty)
}

#[k::function(partial, internal)]
pub fn CollectArms(
    arms: k::Term<ArmPlan>,
    first_result: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CollectArmResult(
    body: k::Term<Plan>,
    first: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    JoinControlTypes(
        first,
        BlockResult(body),
        Problem::MatchArmMismatch(),
        Collect(body, solution),
    )
}

k::equations! {
    for CollectArms;
    check_variant_arm: (PlannedArm::Variant(subject, ty, _, _, body, rest, subject_error), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first,
            ClassifyMismatch(solution, Equate(subject, ty, solution), subject_error)));
    invalid_variant_arm: (PlannedArm::Invalid(reason), _, solution) => WithError(solution, reason);
    checked_payload_error: (PlannedArm::InvalidVariantPayload(subject, expected, reason, checks, subject_error), _, solution) =>
        Collect(ApplyBindingSteps(checks, Pending::Error(reason)),
            ClassifyMismatch(solution, Equate(subject, expected, solution), subject_error));
    unsupported_variant_arm: (PlannedArm::Unsupported(), _, solution) => solution;
    check_literal_arm: (PlannedArm::Literal(literal, body, rest), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first, Collect(literal, solution)));
    check_product_arm: (PlannedArm::Product(_, body, rest), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first, solution));
    check_named_record_arm: (PlannedArm::Record(subject, expected, _, _, body, rest), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first,
            ClassifyMismatch(solution, Equate(subject, expected, solution), "type-mismatch")));
    check_catch_all: (PlannedArm::CatchAll(body, rest), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first, solution));
    checked_all_arms: (PlannedArm::End(), _, solution) => solution;
}

#[k::function(partial, internal)]
pub fn CheckMatchCoverage(
    subject: k::Term<TypeRef>,
    arms: k::Term<ArmPlan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    CheckPatternCoverage(subject, arms, "non-exhaustive-match", solution)
}

#[k::function(partial)]
fn CheckPatternCoverage(
    subject: k::Term<TypeRef>,
    arms: k::Term<ArmPlan>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CheckEnumCoverage(
    subject: k::Term<TypeRef>,
    arms: k::Term<ArmPlan>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CheckFiniteArms(
    arms: k::Term<ArmPlan>,
    regions: k::Term<List<PatternRegion>>,
    count: k::Term<Int>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckPatternCoverage;
    earlier_arm_error: (_, _, _, solution @ Solved::Error(_, _)) => solution;
    #[k::requires(HasProjectedRecordArm(arms))]
    enum_projected_record_match: (subject, arms, missing, solution @ Solved::Yes(types, _)) =>
        CheckProjectedRecordCoverage(SolvedCoverageSubject(subject, types), arms, missing, solution);
    #[k::requires(!HasProjectedRecordArm(arms))]
    matched_scrutinee: (subject, arms, missing, solution @ Solved::Yes(Types::Substitution(bindings, _), _)) =>
        CheckPatternDomain(Walk(subject, bindings), arms, missing, solution);
}

#[k::function(total, internal)]
pub fn HasProjectedRecordArm(arms: k::Term<ArmPlan>) -> k::Term<Bool>;

#[k::function(total)]
fn HasProjectedRecordField(fields: k::Term<List<PlannedVariantBinding>>) -> k::Term<Bool>;

k::equations! {
    for HasProjectedRecordArm;
    record_projected_by_variant_arm: (PlannedArm::Variant(_, _, _, fields, _, rest, _)) =>
        HasProjectedRecordField(fields) || HasProjectedRecordArm(rest);
    record_projected_after_wildcard: (PlannedArm::CatchAll(_, rest)) => HasProjectedRecordArm(rest);
    #[k::equation(owise)]
    no_projected_record_arm: (_) => false;
}

k::equations! {
    for HasProjectedRecordField;
    projected_record_here: ([FieldSlot::ProjectedRecord(_, _, _, _, _, _), ..]) => true;
    projected_tuple_requires_pattern_matrix: ([FieldSlot::ProjectedTuple(_, _, _, _, _), ..]) => true;
    projected_record_under_variant: ([FieldSlot::Nested(_, _, _, _, children, _), rest @ ..]) =>
        HasProjectedRecordField(children) || HasProjectedRecordField(rest);
    no_projected_fields: ([]) => false;
    #[k::equation(owise)]
    inspect_next_projected_record_field: ([_, rest @ ..]) => HasProjectedRecordField(rest);
}

#[k::function(partial)]
fn CheckPatternDomain(
    subject: k::Term<TypeRef>,
    arms: k::Term<ArmPlan>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckPatternDomain;
    boolean_match_domain: (Expected::Fixed(Type::Bool()), arms, missing, solution) =>
        CheckFiniteArms(arms, [Region::Region(map::empty())], 2, missing, solution);
    #[k::requires(crate::record_coverage::HasNestedRecordCase(arms))]
    nested_record_match_domain: (subject @ Expected::NamedRecord(_, _), arms, missing, solution) =>
        crate::record_coverage::CheckSourceRowCoverage(arms, [], subject, missing, solution);
    #[k::requires(!crate::record_coverage::HasNestedRecordCase(arms))]
    named_record_match_domain: (Expected::NamedRecord(name, _), arms, missing, solution) =>
        CheckNamedRecordCoverage(arms, name, set::empty(), [Region::Region(map::empty())], false, missing, solution);
    #[k::equation(owise)]
    legacy_match_domain: (subject, arms, missing, solution) => CheckEnumCoverage(subject, arms, missing, solution);
}

#[k::function(partial)]
fn CheckProjectedRecordCoverage(
    subject: k::Term<TypeRef>,
    arms: k::Term<ArmPlan>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    if crate::record_coverage::CanCheckEnumRecordCoverage(subject, arms) {
        crate::record_coverage::CheckSourceRowCoverage(arms, [], subject, missing, solution)
    } else {
        solution
    }
}

#[k::function(partial)]
fn CheckNamedRecordCoverage(
    arms: k::Term<ArmPlan>,
    name: k::Term<string::String>,
    seen: k::Term<Set<string::String>>,
    regions: k::Term<List<PatternRegion>>,
    wildcard: k::Term<Bool>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial)]
fn CoverNamedRecordArm(
    coverage: k::Term<PatternCoverage>,
    rest: k::Term<ArmPlan>,
    name: k::Term<string::String>,
    seen: k::Term<Set<string::String>>,
    wildcard: k::Term<Bool>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(total)]
fn RecordDomainCovered(
    seen: k::Term<Set<string::String>>,
    regions: k::Term<List<PatternRegion>>,
    wildcard: k::Term<Bool>,
) -> k::Term<Bool> {
    wildcard || (set::size(seen) == 1 && list::size(regions) == 0)
}

#[k::function(partial)]
fn CheckRecordRemainder(
    covered: k::Term<Bool>,
    arms: k::Term<ArmPlan>,
    name: k::Term<string::String>,
    seen: k::Term<Set<string::String>>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckNamedRecordCoverage;
    #[k::requires(string::eq(written, name))]
    specialized_record_constructor: (PlannedArm::Record(_, _, written, crate::record_coverage::RecordTests::Case(tests, _), _, rest), name, seen, regions, wildcard, missing, solution) =>
        CoverNamedRecordArm(SubtractProductTests(regions, tests), rest, name,
            set::union(seen, set::item(written)), wildcard, missing, solution);
    // The frozen checker treats a constructor name outside the subject signature
    // as useful without specializing it into the declared record's fields.
    #[k::requires(string::ne(written, name))]
    alternate_written_record_constructor: (PlannedArm::Record(_, _, written, _, _, rest), name, seen, regions, wildcard, missing, solution) =>
        CheckNamedRecordCoverage(rest, name, set::union(seen, set::item(written)), regions, wildcard, missing, solution);
    record_wildcard_coverage: (arm @ PlannedArm::CatchAll(_, _), name, seen, regions, wildcard, missing, solution) =>
        CheckRecordRemainder(RecordDomainCovered(seen, regions, wildcard), arm, name, seen, missing, solution);
    record_coverage_end: (PlannedArm::End(), name, seen, regions, wildcard, missing, solution) =>
        CheckRecordRemainder(RecordDomainCovered(seen, regions, wildcard), PlannedArm::End(), name, seen, missing, solution);
    #[k::equation(owise)]
    unmodeled_record_match: (_, _, _, _, _, _, solution) => solution;
}

k::equations! {
    for CheckRecordRemainder;
    useful_record_wildcard: (false, PlannedArm::CatchAll(_, rest), name, seen, missing, solution) =>
        CheckNamedRecordCoverage(rest, name, seen, [], true, missing, solution);
    redundant_record_wildcard: (true, PlannedArm::CatchAll(_, _), _, _, _, solution) =>
        WithError(solution, "unreachable-pattern");
    exhaustive_record_match: (true, PlannedArm::End(), _, _, _, solution) => solution;
    non_exhaustive_record_match: (false, PlannedArm::End(), _, _, missing, solution) =>
        WithError(solution, missing);
}

k::equations! {
    for CoverNamedRecordArm;
    useful_record_constructor: (Coverage::Remaining(true, regions), rest, name, seen, wildcard, missing, solution) =>
        CheckNamedRecordCoverage(rest, name, seen, regions, wildcard, missing, solution);
    redundant_record_constructor: (Coverage::Remaining(false, _), _, _, _, _, _, solution) =>
        WithError(solution, "unreachable-pattern");
}

k::equations! {
    for CheckEnumCoverage;
    declared_enum_legacy_coverage: (Expected::DeclaredEnum(_, layout, _), arms, missing, solution) =>
        CheckEnumCoverage(Expected::Fixed(layout), arms, missing, solution);
    ordinary_enum: (Expected::Fixed(AggregateType::Enum(_, variants)), arms, missing, solution) =>
        CheckFiniteArms(arms, [Region::Region(map::empty())], list::size(variants), missing, solution);
    prelude_enum: (Expected::PreludeEnum(_, _), arms, missing, solution) =>
        CheckFiniteArms(arms, [Region::Region(map::empty())], 2, missing, solution);
    #[k::equation(owise)]
    other_subject: (_, _, _, solution) => solution;
}

#[k::function(partial)]
fn VariantFieldTests(
    bindings: k::Term<List<PlannedVariantBinding>>,
    path: k::Term<PatternPath>,
    variant: k::Term<Int>,
) -> k::Term<List<Discriminant>>;

k::equations! {
    for VariantFieldTests;
    tested_nested_field: ([FieldSlot::Nested(field, _, tag, count, children, _), rest @ ..], path, variant) =>
        list::concat(VariantTests(Path::VariantField(path, variant, field), tag, count, children), VariantFieldTests(rest, path, variant));
    skip_binding_field: ([FieldSlot::Field(_, _, _), rest @ ..], path, variant) => VariantFieldTests(rest, path, variant);
    complete_unit_field: ([FieldSlot::UnitConstraint(_, _), rest @ ..], path, variant) => VariantFieldTests(rest, path, variant);
    test_boolean_field: ([FieldSlot::Boolean(field, slot, ty, value), rest @ ..], path, variant) =>
        list::concat(ProductDiscriminants(ProductTest::Boolean(BindingPlace::Local(slot), ty, value, ProductTest::End()),
            Path::VariantField(path, variant, field)), VariantFieldTests(rest, path, variant));
    test_integer_field: ([FieldSlot::Integer(field, slot, ty, literal), rest @ ..], path, variant) =>
        list::concat(ProductDiscriminants(ProductTest::Integer(BindingPlace::Local(slot), ty, literal, ProductTest::End()),
            Path::VariantField(path, variant, field)), VariantFieldTests(rest, path, variant));
    test_projected_product_field: ([FieldSlot::ProjectedProduct(field, _, _, steps), rest @ ..], path, variant) =>
        list::concat(ProductDiscriminants(ExtractProductTests(steps, ProductTest::End()), Path::VariantField(path, variant, field)),
            VariantFieldTests(rest, path, variant));
    all_variant_fields: ([], _, _) => [];
}

#[k::function(partial, internal)]
pub fn VariantTests(
    path: k::Term<PatternPath>,
    variant: k::Term<Int>,
    count: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
) -> k::Term<List<Discriminant>> {
    list::concat(
        list::item(Test::Tag(path, variant, count)),
        VariantFieldTests(bindings, path, variant),
    )
}

#[k::function(partial)]
fn CoverFiniteArm(
    coverage: k::Term<PatternCoverage>,
    rest: k::Term<ArmPlan>,
    count: k::Term<Int>,
    missing: k::Term<string::String>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CoverFiniteArm;
    meaningful_arm: (Coverage::Remaining(true, regions), rest, count, missing, solution) =>
        CheckFiniteArms(rest, regions, count, missing, solution);
    unreachable_arm: (Coverage::Remaining(false, _), _, _, _, solution) => WithError(solution, "unreachable-pattern");
}

k::equations! {
    for CheckFiniteArms;
    subtract_variant: (PlannedArm::Variant(_, _, index, bindings, _, rest, _), regions, count, missing, solution) =>
        CoverFiniteArm(Subtract(regions, VariantTests(Path::Subject(), index, count, bindings)), rest, count, missing, solution);
    subtract_boolean: (PlannedArm::Literal(Pending::Boolean(value, _), _, rest), regions, count, missing, solution) =>
        CoverFiniteArm(Subtract(regions, [Test::Tag(Path::Subject(), kequal::ite(value, 1, 0), count)]),
            rest, count, missing, solution);
    subtract_catch_all: (PlannedArm::CatchAll(_, rest), regions, count, missing, solution) =>
        CoverFiniteArm(Subtract(regions, []), rest, count, missing, solution);
    finite_domain_covered: (PlannedArm::End(), [], _, _, solution) => solution;
    finite_domain_missing: (PlannedArm::End(), [_, _rest @ ..], _, missing, solution) => WithError(solution, missing);
    #[k::equation(owise)]
    unsupported_pattern: (_, _, _, _, solution) => solution;
}

#[k::function(partial, internal)]
pub fn PlanAnnotatedPattern(
    pattern: k::Term<DestructuringPattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::equation]
fn annotated_anonymous_product(
    pattern: TuplePattern,
    ty: TypeRef,
    context: ProductPatternContext,
    value: SourceExpr,
    next: Body,
    destination: BodyDestination,
    scope: Scope,
    id: Int,
    k::term![PlanAnnotatedPattern(
        pattern,
        ty,
        context,
        value,
        next,
        destination,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanProductBinding(pattern, ty, context, value, next, destination, scope, id)
}

k::equations! {
    for PlanAnnotatedPattern;
    annotated_record_fields: (pattern @ Structure::RecordPattern(name, _), ty, context, value, next,
            destination, scope @ Lexical::Scope(visible, _), id) =>
        PlanNamedRecordBinding(name, pattern, ty, context,
            RequirePublic(PatternPublic(context), Pending::AnnotatedInitializer(
                PlanValue(value, ty, ValueScopeFor(visible, destination), Child(id, 1)))),
            next, destination, scope, id);
    annotated_empty_record: (pattern @ Structure::EmptyRecordPattern(name), ty, context, value, next,
            destination, scope @ Lexical::Scope(visible, _), id) =>
        PlanNamedRecordBinding(name, pattern, ty, context,
            RequirePublic(PatternPublic(context), Pending::AnnotatedInitializer(
                PlanValue(value, ty, ValueScopeFor(visible, destination), Child(id, 1)))),
            next, destination, scope, id);
    #[k::equation(owise)]
    annotated_variant_fields: (pattern, ty, context, value, next, destination, scope @ Lexical::Scope(visible, _), id) =>
        Pending::VariantBinding(ty,
            RequirePublic(PatternPublic(context), Pending::AnnotatedInitializer(
                PlanValue(value, ty, ValueScopeFor(visible, destination), Child(id, 1)))),
            PlanVariantContinuation(pattern, next, ty, ty, destination, scope, context, Child(id, 2)), "enum-scrutinee-mismatch");
}

#[k::function(partial, internal)]
pub fn PlanNamedRecordBinding(
    name: k::Term<ScopedName>,
    pattern: k::Term<StructuredBindingPattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<Plan>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanNamedRecordBinding;
    #[k::requires(crate::invoke::HasBinding(visible, Qualified::Type(IdentifierText(owner))))]
    #[k::requires(!crate::invoke::HasBinding(visible, Qualified::Namespace(IdentifierText(owner))))]
    record_variant_binding: (starstream_syntax::Scope::Qualified(owner, member), pattern, ty, context, value, next,
            destination, scope @ Lexical::Scope(visible, _), id) =>
        Pending::VariantBinding(ty, value,
            PlanNamedVariantArm(SelectVariant(starstream_syntax::Scope::Qualified(owner, member), visible), pattern, next, ty,
                destination, scope, context, Child(id, 2), PlannedArm::End()), "type-mismatch");
    #[k::requires(crate::invoke::HasBinding(visible, Qualified::Namespace(IdentifierText(owner))))]
    namespace_record_variant_binding: (starstream_syntax::Scope::Qualified(owner, starstream_syntax::Scope::Qualified(enum_name, variant_name)),
            pattern, ty, context, value, next, destination, scope @ Lexical::Scope(visible, _), id) =>
        PlanResolvedRecordBinding(
            SelectVariant(starstream_syntax::Scope::Qualified(owner, starstream_syntax::Scope::Qualified(enum_name, variant_name)), visible),
            starstream_syntax::Scope::Qualified(owner, starstream_syntax::Scope::Qualified(enum_name, variant_name)),
            pattern, ty, context, value, next, destination, scope, id);
    #[k::equation(owise)]
    ordinary_record_binding: (name, pattern, ty, context, value, next, destination, scope @ Lexical::Scope(visible, _), id) =>
        crate::record::PlanRecordBinding(crate::record::RecordPatternType(name, visible), crate::record::WrittenRecordName(name),
            pattern, ty, context, value, next, destination, scope, id);
}

#[k::function(partial)]
fn PlanResolvedRecordBinding(
    variant: k::Term<VariantSelection>,
    name: k::Term<ScopedName>,
    pattern: k::Term<StructuredBindingPattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<Plan>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanResolvedRecordBinding;
    qualified_enum_constructor: (variant @ Selected::Known(_, _, _), _, pattern, ty, context, value, next, destination, scope, id) =>
        Pending::VariantBinding(ty, value,
            PlanNamedVariantArm(variant, pattern, next, ty, destination, scope, context, Child(id, 2), PlannedArm::End()),
            "type-mismatch");
    #[k::equation(owise)]
    record_constructor: (_, name, pattern, ty, context, value, next, destination, scope @ Lexical::Scope(visible, _), id) =>
        crate::record::PlanRecordBinding(crate::record::RecordPatternType(name, visible), crate::record::WrittenRecordName(name),
            pattern, ty, context, value, next, destination, scope, id);
}
