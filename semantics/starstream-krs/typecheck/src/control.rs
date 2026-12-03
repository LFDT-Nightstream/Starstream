//! Check branch bodies, scalar patterns and control effects.

use crate::abi::{NarrowAbiScope, ProbeAbi};
use crate::names::IdentifierText;
use crate::pattern_coverage::{Coverage, Discriminant, Path, PatternCoverage, PatternPath, PatternRegion, Region, Subtract, Test};
use crate::plan::{ValueBindings, ValueScope, ValueScopeFor, WithValueBindings,
    ApplyControlResult, Binding, BindingName, BindingPlace, BodyDestination, BoundName, Child, Collect,
    DiscardDestination, EmptyTail, InferBranchDestination, Lexical, Pending, Plan, PlanBody,
    PlanRadix, PlanValue, Scope, WithError,
};
use crate::product::{
    BindProduct, BindingState, BindingStep, ExtractProductTests, PatternContext, PatternState,
    PlanBoundBody, PlanProductBinding, ProductTest, ProductTests,
};
use crate::types::{ClassifyMismatch, Equate, Expected, JoinControlTypes, Problem, Solution, Solved, TypeRef, Types, Walk};
use crate::variants::{
    FieldSlot, HasNestedField, PlanNamedVariantArm, PlanTupleVariantArm, PlanUnitVariantArm, PlannedVariantBinding, SelectVariant, TuplePatternFields,
};
use k::builtin::{Bool, Int, List, Map, Set, list, map, set, string};
use starstream_syntax::pattern::{DestructuringPattern, Structure, StructuredBindingPattern};
use starstream_syntax::{
    ArmSyntax, ArmsSyntax, Body, BracedBlock, BracedBlockSyntax, ConditionalExpr, ConditionalSyntax, ElseBranches, MatchArm,
    MatchArms, Otherwise, RadixInteger, RadixTokenText, ScalarLiteral, ScalarPattern,
    SourceExpr, SourceIdentifier, TuplePattern, Type, UnitExpr,
};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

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
        ApplyControlResult(result, Pending::Branch(ProbeAbi(name, abi, visible, Child(id, 1)),
            PlanBody(BracedContents(yes), InferBranchDestination(result),
                Lexical::Scope(NarrowAbiScope(name, abi, visible, id), set::empty()), Child(id, 2)),
            PlanElse(rest, InferBranchDestination(result), visible, Child(id, 3))));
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
            Expected::Inferred(Child(id, 2)), Expected::Inferred(Child(id, 3)), result, Problem::IfBranchMismatch());
    missing_else_value: (ConditionalSyntax::ConditionalWithoutElse(condition, yes), result, visible, id) =>
        Pending::JoinValues(
            PlanValue(condition, Expected::Fixed(Type::Bool()), visible, Child(id, 1)),
            PlanBranchValue(BracedContents(yes), Expected::Inferred(Child(id, 2)), visible, Child(id, 2)),
            Pending::Unit(Expected::Fixed(AggregateType::Unit())),
            Expected::Inferred(Child(id, 2)), Expected::Fixed(AggregateType::Unit()), result, "value-in-if-without-else");
    abi_branch_value: (ConditionalSyntax::ConditionalIs(name, abi, yes, rest), result, visible, id) =>
        Pending::JoinValues(ProbeAbi(name, abi, ValueBindings(visible), Child(id, 1)),
            PlanBranchValue(BracedContents(yes), Expected::Inferred(Child(id, 2)), WithValueBindings(visible, NarrowAbiScope(name, abi, ValueBindings(visible), id)), Child(id, 2)),
            PlanElseValue(rest, Expected::Inferred(Child(id, 3)), visible, Child(id, 3)),
            Expected::Inferred(Child(id, 2)), Expected::Inferred(Child(id, 3)), result, Problem::IfBranchMismatch());
    abi_branch_value_without_else: (ConditionalSyntax::ConditionalIsWithoutElse(name, abi, yes), result, visible, id) =>
        Pending::JoinValues(ProbeAbi(name, abi, ValueBindings(visible), Child(id, 1)),
            PlanBranchValue(BracedContents(yes), Expected::Inferred(Child(id, 2)), WithValueBindings(visible, NarrowAbiScope(name, abi, ValueBindings(visible), id)), Child(id, 2)),
            Pending::Unit(Expected::Fixed(AggregateType::Unit())),
            Expected::Inferred(Child(id, 2)), Expected::Fixed(AggregateType::Unit()), result, "value-in-if-without-else");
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
    unsupported_value_block: (_, _, _, _) => Pending::Unsupported();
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
    ApplyControlResult(result, Pending::Branch(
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
    ))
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
    fallback: k::Term<Body>,
    next: k::Term<Body>,
    result: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanLetElse;
    literal_let_else: (pattern, ty, value, fallback, next, result, Lexical::Scope(visible, declared), id) =>
        Pending::LetElse(PlanValue(value, ty, ValueScopeFor(visible, result), Child(id, 1)),
            PlanPatternLiteral(pattern, ty),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)),
            PlanBody(fallback, DiscardDestination(result),
                Lexical::Scope(visible, set::empty()), Child(id, 3)));
}

#[k::function(partial, internal)]
pub fn PlanVariantLetElse(
    pattern: k::Term<DestructuringPattern>, value: k::Term<SourceExpr>, fallback: k::Term<Body>,
    next: k::Term<Body>, result: k::Term<BodyDestination>, scope: k::Term<Scope>, id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanVariantLetElse;
    positional_variant: (pattern @ Structure::NamedTuplePattern(_, _), value, fallback, next, result,
            scope @ Lexical::Scope(visible, _), id) =>
        Pending::VariantLetElse(Expected::Inferred(id), PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, result), Child(id, 1)),
            PlanVariantContinuation(pattern, next, Expected::Inferred(id), result, scope, Child(id, 2)),
            PlanBody(fallback, DiscardDestination(result), Lexical::Scope(visible, set::empty()), Child(id, 3)));
    #[k::equation(owise)]
    unsupported_let_else_pattern: (_, _, _, _, _, _, _) => Pending::Unsupported();
}

#[k::function(partial, internal)]
pub fn PlanDestructure(
    pattern: k::Term<StructuredBindingPattern>, value: k::Term<SourceExpr>, next: k::Term<Body>,
    result: k::Term<BodyDestination>, scope: k::Term<Scope>, id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::equation]
fn tuple_destructure(
    pattern: TuplePattern, value: SourceExpr, next: Body, result: BodyDestination, scope: Scope, id: Int,
    k::term![PlanDestructure(pattern, value, next, result, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanProductBinding(pattern, Expected::Inferred(id), PatternContext::Let(false, false), value, next, result, scope, id)
}

k::equations! {
    for PlanDestructure;
    #[k::equation(owise)]
    scoped_destructure: (pattern, value, next, result, scope @ Lexical::Scope(visible, _), id) =>
        Pending::VariantBinding(Expected::Inferred(id), PlanValue(value, Expected::Inferred(id), ValueScopeFor(visible, result), Child(id, 1)),
            PlanVariantContinuation(pattern, next, Expected::Inferred(id), result, scope, Child(id, 2)));
}

#[k::function(partial, internal)]
pub fn PlanVariantContinuation(
    pattern: k::Term<StructuredBindingPattern>, next: k::Term<Body>, subject: k::Term<TypeRef>,
    result: k::Term<BodyDestination>, scope: k::Term<Scope>, id: k::Term<Int>,
) -> k::Term<ArmPlan>;

k::equations! {
    for PlanVariantContinuation;
    positional_variant_continuation: (Structure::NamedTuplePattern(name, fields), next, subject, result,
            scope @ Lexical::Scope(visible, _), id) =>
        FlatVariantBinding(PlanTupleVariantArm(SelectVariant(name, visible), TuplePatternFields(fields), next, subject,
            result, scope, id, PlannedArm::End()));
    empty_variant_continuation: (Structure::EmptyNamedTuplePattern(name), next, subject, result,
            scope @ Lexical::Scope(visible, _), id) =>
        PlanTupleVariantArm(SelectVariant(name, visible), [], next, subject, result, scope, id, PlannedArm::End());
    #[k::equation(owise)]
    unsupported_structured_binding: (_, _, _, _, _, _) => PlannedArm::Unsupported();
}

// Nested pattern logic for match has an ordered failure continuation. The
// let binding path has its own refutability checks and currently admits flat fields.
#[k::function(total)]
fn FlatVariantBinding(arm: k::Term<ArmPlan>) -> k::Term<ArmPlan>;

k::equations! {
    for FlatVariantBinding;
    #[k::requires(HasNestedField(bindings))]
    nested_binding_pending: (PlannedArm::Variant(_, _, _, bindings, _, _)) => PlannedArm::Unsupported();
    #[k::equation(owise)]
    unchanged_flat_binding: (arm) => arm;
}

#[k::function(partial, internal)]
pub fn CollectVariantBinding(arm: k::Term<ArmPlan>, irrefutable: k::Term<Bool>, solution: k::Term<Solution>) -> k::Term<Solution>;

k::equations! {
    for CollectVariantBinding;
    match_then_continue: (PlannedArm::Variant(subject, expected, _, _, next, _), irrefutable, solution) =>
        Collect(next, RequireIrrefutableVariant(irrefutable, expected,
            ClassifyMismatch(solution, Equate(subject, expected, solution), "enum-scrutinee-mismatch")));
    invalid_variant_pattern: (PlannedArm::Invalid(reason), _, solution) => WithError(solution, reason);
    unsupported_let_else_variant: (PlannedArm::Unsupported(), _, solution) => solution;
}

#[k::function(partial, internal)]
pub fn RequireIrrefutableVariant(
    required: k::Term<Bool>, ty: k::Term<TypeRef>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for RequireIrrefutableVariant;
    has_fallback: (false, _, solution) => solution;
    // The positional binder currently admits only identifier and wildcard fields.
    // These cover every payload once the selected constructor is the only variant.
    #[k::requires(list::size(variants) == 1)]
    single_variant_covers_type: (true, Expected::Fixed(AggregateType::Enum(_, variants)), solution) => solution;
    #[k::equation(owise)]
    refutable_binding_needs_fallback: (true, _, solution) => WithError(solution, "refutable-let-pattern");
}

#[k::function(partial, internal)]
pub fn WithVariantFallback(arm: k::Term<ArmPlan>, fallback: k::Term<Plan>) -> k::Term<ArmPlan>;

k::equations! {
    for WithVariantFallback;
    fallback_cases: (PlannedArm::Variant(subject, ty, index, fields, next, PlannedArm::End()), fallback) =>
        PlannedArm::Variant(subject, ty, index, fields, next, PlannedArm::CatchAll(fallback, PlannedArm::End()));
}

#[k::function(partial, internal)]
pub fn CheckFallback(fallback: k::Term<Plan>, solution: k::Term<Solution>) -> k::Term<Solution> {
    RequireExit(Diverges(fallback), Collect(fallback, solution))
}

#[k::function(total, internal)]
pub fn RequireExit(diverges: k::Term<Bool>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn Diverges(plan: k::Term<Plan>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn ArmsDiverge(arms: k::Term<ArmPlan>) -> k::Term<Bool>;

k::equations! {
    for RequireExit;
    check_exiting_fallback: (true, solution) => solution;
    reject_fallthrough_fallback: (false, solution) => WithError(solution, "let-else-fallthrough");
}

k::equations! {
    for Diverges;
    use Pending::*;
    always_returns: (Return(_, _)) => true;
    always_resumes: (Resume()) => true;
    always_traps: (Trap()) => true;
    returns_before_next: (CheckRemainder(_, _)) => true;
    control_result_exit: (ControlResult(body, _, _)) => Diverges(body);
    both_branches_exit: (Branch(_, yes, no)) => Diverges(yes) && Diverges(no);
    followed_branches: (BranchThen(branch, next)) => Diverges(branch) || Diverges(next);
    after_loop: (Loop(_, _, next)) => Diverges(next);
    after_captured_assignment: (CapturedWrite(_, _, _, _, next)) => Diverges(next);
    after_try: (Try(subject, _, next)) => Diverges(subject) || Diverges(next);
    all_arms_exit: (Match(_, _, _, arms)) => ArmsDiverge(arms);
    after_pattern_check: (CheckBindingType(_, _, next)) => Diverges(next);
    after_discard: (Discard(_, next)) => Diverges(next);
    after_binding: (Binding(_, _, _, _, _, next)) => Diverges(next);
    after_storage_write: (StorageWrite(_, _, _, _, next)) => Diverges(next);
    after_write: (Write(_, _, _, _, _, next)) => Diverges(next);
    after_initialization: (Initialize(_, _, next)) => Diverges(next);
    after_let_else: (LetElse(_, _, next, fallback)) => Diverges(next) && Diverges(fallback);
    after_variant_let_else: (VariantLetElse(_, _, success, fallback)) => ArmsDiverge(success) && Diverges(fallback);
    after_variant_binding: (VariantBinding(_, _, success)) => ArmsDiverge(success);
    #[k::equation(owise)]
    has_fallthrough: (_) => false;
}

k::equations! {
    for ArmsDiverge;
    all_variant_arms_exit: (PlannedArm::Variant(_, _, _, _, body, rest)) => Diverges(body) && ArmsDiverge(rest);
    all_literal_arms_exit: (PlannedArm::Literal(_, body, rest)) => Diverges(body) && ArmsDiverge(rest);
    all_product_arms_exit: (PlannedArm::Product(_, body, rest)) => Diverges(body) && ArmsDiverge(rest);
    all_catch_all_arms_exit: (PlannedArm::CatchAll(body, rest)) => Diverges(body) && ArmsDiverge(rest);
    after_last_arm: (PlannedArm::End()) => true;
    variant_pattern_error: (PlannedArm::Invalid(_)) => false;
    unsupported_variant_pattern: (PlannedArm::Unsupported()) => false;
}

// An explicit return transfers control to the function caller. A block
// without a tail still has unit as its static expression type.
#[k::function(partial, internal)]
pub fn BlockResult(plan: k::Term<Plan>) -> k::Term<TypeRef>;

#[k::function(partial, internal)]
pub fn FirstArmResult(arms: k::Term<ArmPlan>) -> k::Term<TypeRef>;

k::equations! {
    for BlockResult;
    use Pending::*;
    value_tail: (Tail(ty, _)) => Expected::Fixed(ty);
    handler_value_tail: (HandlerTail(ty, _)) => Expected::Fixed(ty);
    inferred_tail: (UnusedTail(ty, _)) => ty;
    inferred_branch_tail: (InferredBranchTail(ty, _)) => ty;
    contextual_control_tail: (ControlResult(body, _, _)) => BlockResult(body);
    after_return: (CheckRemainder(_, rest)) => BlockResult(rest);
    branch_tail: (Branch(_, yes, _)) => BlockResult(yes);
    optional_branch_tail: (NoElse(_, _, fallback)) => BlockResult(fallback);
    followed_branch_tail: (BranchThen(_, next)) => BlockResult(next);
    after_loop_tail: (Loop(_, _, next)) => BlockResult(next);
    after_yield_tail: (Yield(_, next)) => BlockResult(next);
    after_try_tail: (Try(_, _, next)) => BlockResult(next);
    match_tail: (Match(_, _, _, arms)) => FirstArmResult(arms);
    discard_tail: (Discard(_, next)) => BlockResult(next);
    binding_tail: (Binding(_, _, _, _, _, next)) => BlockResult(next);
    storage_write_tail: (StorageWrite(_, _, _, _, next)) => BlockResult(next);
    capture_write_tail: (CapturedWrite(_, _, _, _, next)) => BlockResult(next);
    write_tail: (Write(_, _, _, _, _, next)) => BlockResult(next);
    initialized_local_tail: (Initialize(_, _, next)) => BlockResult(next);
    pattern_check_tail: (CheckBindingType(_, _, next)) => BlockResult(next);
    let_else_tail: (LetElse(_, _, next, _)) => BlockResult(next);
    variant_let_else_tail: (VariantLetElse(_, _, success, _)) => FirstArmResult(success);
    variant_binding_tail: (VariantBinding(_, _, success)) => FirstArmResult(success);
    #[k::equation(owise)]
    without_tail: (_) => Expected::Fixed(AggregateType::Unit());
}

k::equations! {
    for FirstArmResult;
    variant_arm_result: (PlannedArm::Variant(_, _, _, _, body, _)) => BlockResult(body);
    literal_arm_result: (PlannedArm::Literal(_, body, _)) => BlockResult(body);
    product_arm_result: (PlannedArm::Product(_, body, _)) => BlockResult(body);
    remaining_arm_result: (PlannedArm::CatchAll(body, _)) => BlockResult(body);
    empty_match_result: (PlannedArm::End()) => Expected::Fixed(AggregateType::Unit());
    invalid_arm_result: (PlannedArm::Invalid(_)) => Expected::Fixed(AggregateType::Unit());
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
    Product { tests: ProductTests, body: Plan, rest: ArmPlan },
    #[k::syntax("#armVariant({subject}, {ty}, {index}, {bindings}, {body}, {rest})")]
    Variant { subject: TypeRef, ty: TypeRef, index: Int, bindings: List<PlannedVariantBinding>, body: Plan, rest: ArmPlan },
    #[k::syntax("#invalidMatchArm({reason})")]
    Invalid { reason: string::String },
    #[k::syntax("#unsupportedMatchArm")]
    Unsupported(),
    #[k::syntax("#endArms")]
    End(),
}

#[k::function(partial, internal)]
pub fn PlanArms(
    arms: k::Term<MatchArms>,
    slot: k::Term<Int>,
    scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanArm(
    arm: k::Term<MatchArm>,
    slot: k::Term<Int>,
    scrutinee: k::Term<TypeRef>,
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
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<BindingName, Binding>>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanPatternLiteral(literal: k::Term<ScalarLiteral>, ty: k::Term<TypeRef>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanEmptyMatch(
    subject: k::Term<SourceExpr>, visible: k::Term<ValueScope>, id: k::Term<Int>,
) -> k::Term<Plan> {
    EmptyMatchWithSubject(id, PlanValue(subject, Expected::Inferred(id), visible, Child(id, 1)))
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
    more_arms: (ArmsSyntax::More(arm, rest), slot, ty, result, visible, id) =>
        PlanArm(arm, slot, ty, result, visible, Child(id, 1),
            PlanArms(rest, slot, ty, result, visible, Child(id, 2)));
    trailing_comma: (ArmsSyntax::Trailing(arm), slot, ty, result, visible, id) =>
        PlanArm(arm, slot, ty, result, visible, Child(id, 1), PlannedArm::End());
}

#[k::equation]
fn last_arm(
    arm: MatchArm,
    slot: Int,
    ty: TypeRef,
    result: BodyDestination,
    visible: Map,
    id: Int,
    k::term![PlanArms(arm, slot, ty, result, visible, id)]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlanArm(
        arm,
        slot,
        ty,
        result,
        visible,
        Child(id, 1),
        PlannedArm::End(),
    )
}

k::equations! {
    for PlanArm;
    arm_body: (ArmSyntax::Arm(pat, body), slot, ty, result, visible, id, rest) =>
        PlanPattern(pat, body, slot, ty, result, visible, id, rest);
}

#[k::equation]
fn unit_variant_arm(
    name: starstream_syntax::QualifiedName, body: Body, ty: TypeRef,
    result: BodyDestination, visible: Map, id: Int, rest: ArmPlan,
    k::term![PlanPattern(name, body, _, ty, result, visible, id, rest)]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlanUnitVariantArm(SelectVariant(name, visible), body, ty, result, visible, id, rest)
}

#[k::equation]
fn tuple_binding_arm(
    pattern: TuplePattern, body: Body, slot: Int, ty: TypeRef, result: BodyDestination,
    visible: Map, id: Int, rest: ArmPlan,
    k::term![PlanPattern(pattern, body, slot, ty, result, visible, id, rest)]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    TupleBindingArm(
        BindProduct(pattern, ty, BindingPlace::Local(slot), PatternContext::Match(),
            BindingState::Ready(Lexical::Scope(visible, set::empty()), BindingStep::End()), Child(id, 1)),
        body, result, Child(id, 2), rest,
    )
}

#[k::function(partial, internal)]
pub fn TupleBindingArm(
    binding: k::Term<PatternState>, body: k::Term<Body>, result: k::Term<BodyDestination>,
    id: k::Term<Int>, rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

k::equations! {
    for TupleBindingArm;
    tuple_match_bindings: (binding @ BindingState::Ready(_, steps), body, result, id, rest) =>
        PlanTupleTests(ExtractProductTests(steps, ProductTest::End()), PlanBoundBody(binding, body, result, id), rest);
    rejected_tuple_bindings: (BindingState::Error(reason), _, _, _, _) => PlannedArm::Invalid(reason);
    unsupported_product_pattern: (BindingState::Unsupported(), _, _, _, _) => PlannedArm::Unsupported();
}

#[k::function(total, internal)]
pub fn PlanTupleTests(tests: k::Term<ProductTests>, body: k::Term<Plan>, rest: k::Term<ArmPlan>) -> k::Term<ArmPlan>;

k::equations! {
    for PlanTupleTests;
    all_elements_covered: (ProductTest::End(), body, rest) => PlannedArm::CatchAll(body, rest);
    test_tuple_elements: (tests @ ProductTest::Boolean(_, _, _, _), body, rest) => PlannedArm::Product(tests, body, rest);
}

k::equations! {
    for PlanPattern;
    named_variant_arm: (pattern @ Structure::RecordPattern(name, _),
            body, _, ty, result, visible, id, rest) =>
        PlanNamedVariantArm(SelectVariant(name, visible), pattern, body, ty, result, visible, id, rest);
    empty_named_variant_arm: (pattern @ Structure::EmptyRecordPattern(name),
            body, _, ty, result, visible, id, rest) =>
        PlanNamedVariantArm(SelectVariant(name, visible), pattern, body, ty, result, visible, id, rest);
    tuple_variant_arm: (starstream_syntax::pattern::Structure::NamedTuplePattern(name, fields),
            body, _, ty, result, visible, id, rest) =>
        PlanTupleVariantArm(SelectVariant(name, visible), TuplePatternFields(fields), body, ty, result,
            Lexical::Scope(visible, set::empty()), id, rest);
    empty_tuple_variant_arm: (starstream_syntax::pattern::Structure::EmptyNamedTuplePattern(name),
            body, _, ty, result, visible, id, rest) =>
        PlanTupleVariantArm(SelectVariant(name, visible), [], body, ty, result, Lexical::Scope(visible, set::empty()), id, rest);
    #[k::equation(owise)]
    remaining_pattern_forms: (_, _, _, _, _, _, _, _) => PlannedArm::Unsupported();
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
    k::term![PlanPattern(name, body, _, _, result, visible, id, rest)]: k::Term<ArmPlan>,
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
    k::term![PlanPattern(name, body, slot, ty, result, visible, id, rest)]: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    PlannedArm::CatchAll(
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
    k::term![PlanPattern(pat, body, _, ty, result, visible, id, rest)]: k::Term<ArmPlan>,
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
    PlanRadix(RadixTokenText(token), ty)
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
pub fn CollectArms(arms: k::Term<ArmPlan>, first_result: k::Term<TypeRef>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CollectArmResult(body: k::Term<Plan>, first: k::Term<TypeRef>, solution: k::Term<Solution>) -> k::Term<Solution> {
    JoinControlTypes(first, BlockResult(body), Problem::MatchArmMismatch(), Collect(body, solution))
}

k::equations! {
    for CollectArms;
    check_variant_arm: (PlannedArm::Variant(subject, ty, _, _, body, rest), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first,
            ClassifyMismatch(solution, Equate(subject, ty, solution), "enum-scrutinee-mismatch")));
    invalid_variant_arm: (PlannedArm::Invalid(reason), _, solution) => WithError(solution, reason);
    unsupported_variant_arm: (PlannedArm::Unsupported(), _, solution) => solution;
    check_literal_arm: (PlannedArm::Literal(literal, body, rest), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first, Collect(literal, solution)));
    check_product_arm: (PlannedArm::Product(_, body, rest), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first, solution));
    check_catch_all: (PlannedArm::CatchAll(body, rest), first, solution) =>
        CollectArms(rest, first, CollectArmResult(body, first, solution));
    checked_all_arms: (PlannedArm::End(), _, solution) => solution;
}

#[k::function(partial, internal)]
pub fn CheckMatchCoverage(
    subject: k::Term<TypeRef>, arms: k::Term<ArmPlan>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CheckEnumCoverage(
    subject: k::Term<TypeRef>, arms: k::Term<ArmPlan>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CheckEnumArms(
    arms: k::Term<ArmPlan>, regions: k::Term<List<PatternRegion>>, variants: k::Term<Int>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CheckMatchCoverage;
    earlier_arm_error: (_, _, solution @ Solved::Error(_, _)) => solution;
    matched_scrutinee: (subject, arms, solution @ Solved::Yes(Types::Substitution(bindings, _), _)) =>
        CheckEnumCoverage(Walk(subject, bindings), arms, solution);
}

k::equations! {
    for CheckEnumCoverage;
    ordinary_enum: (Expected::Fixed(AggregateType::Enum(_, variants)), arms, solution) =>
        CheckEnumArms(arms, [Region::Region(map::empty())], list::size(variants), solution);
    prelude_enum: (Expected::PreludeEnum(_, _), arms, solution) =>
        CheckEnumArms(arms, [Region::Region(map::empty())], 2, solution);
    #[k::equation(owise)]
    other_subject: (_, _, solution) => solution;
}


#[k::function(partial)]
fn VariantFieldTests(
    bindings: k::Term<List<PlannedVariantBinding>>, path: k::Term<PatternPath>, variant: k::Term<Int>,
) -> k::Term<List<Discriminant>>;

k::equations! {
    for VariantFieldTests;
    tested_nested_field: ([FieldSlot::Nested(field, _, tag, count, children), rest @ ..], path, variant) =>
        list::concat(VariantTests(Path::VariantField(path, variant, field), tag, count, children), VariantFieldTests(rest, path, variant));
    skip_binding_field: ([FieldSlot::Field(_, _, _), rest @ ..], path, variant) => VariantFieldTests(rest, path, variant);
    all_variant_fields: ([], _, _) => [];
}

#[k::function(partial)]
fn VariantTests(
    path: k::Term<PatternPath>, variant: k::Term<Int>, count: k::Term<Int>, bindings: k::Term<List<PlannedVariantBinding>>,
) -> k::Term<List<Discriminant>> {
    list::concat(list::item(Test::Tag(path, variant, count)), VariantFieldTests(bindings, path, variant))
}

#[k::function(partial)]
fn CoverEnumArm(
    coverage: k::Term<PatternCoverage>, rest: k::Term<ArmPlan>, variants: k::Term<Int>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for CoverEnumArm;
    meaningful_arm: (Coverage::Remaining(true, regions), rest, variants, solution) =>
        CheckEnumArms(rest, regions, variants, solution);
    unreachable_arm: (Coverage::Remaining(false, _), _, _, solution) => WithError(solution, "unreachable-pattern");
}

k::equations! {
    for CheckEnumArms;
    subtract_variant: (PlannedArm::Variant(_, _, index, bindings, _, rest), regions, variants, solution) =>
        CoverEnumArm(Subtract(regions, VariantTests(Path::Subject(), index, variants, bindings)), rest, variants, solution);
    subtract_catch_all: (PlannedArm::CatchAll(_, rest), regions, variants, solution) =>
        CoverEnumArm(Subtract(regions, []), rest, variants, solution);
    enum_domain_covered: (PlannedArm::End(), [], _, solution) => solution;
    enum_domain_missing: (PlannedArm::End(), [_, _rest @ ..], _, solution) => WithError(solution, "non-exhaustive-match");
    #[k::equation(owise)]
    unsupported_pattern: (_, _, _, solution) => solution;
}
