//! Check branch bodies, scalar patterns and control effects.

use crate::names::IdentifierText;
use crate::plan::{
    Binding, BindingPlace, BodyDestination, BoundName, Child, Collect, Destination, FunctionType,
    Lexical, Pending, Plan, PlanBody, PlanRadix, PlanValue, Scope, WithError,
};
use crate::types::{Equate, Expected, Solution, TypeRef};
use k::builtin::{Bool, Int, Map, map, set, string};
use starstream_syntax::{
    ArmSyntax, ArmsSyntax, Body, ElseBranches, MatchArm, MatchArms, NegativeZero, Otherwise,
    RadixInteger, RadixTokenText, ScalarLiteral, ScalarPattern, SourceExpr, SourceIdentifier, UnitExpr,
    Type,
};
use starstream_typed_ast::value_type::AggregateType;

#[k::function(partial, internal)]
pub fn PlanConditional(
    condition: k::Term<SourceExpr>,
    yes: k::Term<Body>,
    rest: k::Term<ElseBranches>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    Pending::Branch(
        PlanValue(
            condition,
            Expected::Fixed(Type::Bool()),
            visible,
            Child(id, 1),
        ),
        PlanBody(
            yes,
            result,
            Lexical::Scope(visible, set::empty()),
            Child(id, 2),
        ),
        PlanElse(rest, result, visible, Child(id, 3)),
    )
}

#[k::function(partial, internal)]
pub fn PlanElse(
    rest: k::Term<ElseBranches>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanElse;
    else_block: (Otherwise::Else(body), ty, visible, id) =>
        PlanBody(body, ty, Lexical::Scope(visible, set::empty()), id);
    else_if: (Otherwise::ElseIf(condition, yes, rest), ty, visible, id) =>
        PlanConditional(condition, yes, rest, ty, visible, id);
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
        Pending::LetElse(PlanValue(value, ty, visible, Child(id, 1)),
            PlanPatternLiteral(pattern, ty),
            PlanBody(next, result, Lexical::Scope(visible, declared), Child(id, 2)),
            PlanBody(fallback, Destination::Discards(FunctionType(result)),
                Lexical::Scope(visible, set::empty()), Child(id, 3)));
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
    returns_before_next: (CheckRemainder(_, _)) => true;
    both_branches_exit: (Branch(_, yes, no)) => Diverges(yes) && Diverges(no);
    all_arms_exit: (Match(_, _, _, arms)) => ArmsDiverge(arms);
    after_pattern_check: (CheckBindingType(_, _, next)) => Diverges(next);
    after_discard: (Discard(_, next)) => Diverges(next);
    after_binding: (Binding(_, _, _, _, _, next)) => Diverges(next);
    after_storage_write: (StorageWrite(_, _, next)) => Diverges(next);
    after_write: (Write(_, _, next)) => Diverges(next);
    after_let_else: (LetElse(_, _, next, fallback)) => Diverges(next) && Diverges(fallback);
    #[k::equation(owise)]
    has_fallthrough: (_) => false;
}

k::equations! {
    for ArmsDiverge;
    all_literal_arms_exit: (PlannedArm::Literal(_, body, rest)) => Diverges(body) && ArmsDiverge(rest);
    all_catch_all_arms_exit: (PlannedArm::CatchAll(body, rest)) => Diverges(body) && ArmsDiverge(rest);
    after_last_arm: (PlannedArm::End()) => true;
}

// An explicit return transfers control to the function caller. A block
// without a tail still has unit as its static expression type.
#[k::function(partial, internal)]
pub fn BlockResult(plan: k::Term<Plan>) -> k::Term<TypeRef>;

#[k::function(partial, internal)]
pub fn FirstArmResult(arms: k::Term<ArmPlan>) -> k::Term<TypeRef>;

#[k::function(partial, internal)]
pub fn CheckArmResults(
    arms: k::Term<ArmPlan>,
    expected: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for BlockResult;
    use Pending::*;
    value_tail: (Tail(ty, _)) => Expected::Fixed(ty);
    inferred_tail: (UnusedTail(ty, _)) => ty;
    after_return: (CheckRemainder(_, rest)) => BlockResult(rest);
    branch_tail: (Branch(_, yes, _)) => BlockResult(yes);
    match_tail: (Match(_, _, _, arms)) => FirstArmResult(arms);
    discard_tail: (Discard(_, next)) => BlockResult(next);
    binding_tail: (Binding(_, _, _, _, _, next)) => BlockResult(next);
    storage_write_tail: (StorageWrite(_, _, next)) => BlockResult(next);
    write_tail: (Write(_, _, next)) => BlockResult(next);
    pattern_check_tail: (CheckBindingType(_, _, next)) => BlockResult(next);
    let_else_tail: (LetElse(_, _, next, _)) => BlockResult(next);
    #[k::equation(owise)]
    without_tail: (_) => Expected::Fixed(AggregateType::Unit());
}

k::equations! {
    for FirstArmResult;
    literal_arm_result: (PlannedArm::Literal(_, body, _)) => BlockResult(body);
    remaining_arm_result: (PlannedArm::CatchAll(body, _)) => BlockResult(body);
    empty_match_result: (PlannedArm::End()) => Expected::Fixed(AggregateType::Unit());
}

k::equations! {
    for CheckArmResults;
    use PlannedArm::*;
    compare_literal_result: (Literal(_, body, rest), expected, solution) =>
        CheckArmResults(rest, expected, Equate(BlockResult(body), expected, solution));
    compare_catch_all_result: (CatchAll(body, rest), expected, solution) =>
        CheckArmResults(rest, expected, Equate(BlockResult(body), expected, solution));
    agreement_processed: (End(), _, solution) => solution;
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
    #[k::syntax("#endArms")]
    End(),
}

#[k::function(partial, internal)]
pub fn PlanArms(
    arms: k::Term<MatchArms>,
    slot: k::Term<Int>,
    scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanArm(
    arm: k::Term<MatchArm>,
    slot: k::Term<Int>,
    scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    visible: k::Term<Map<SourceIdentifier, Binding>>,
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
    visible: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanPatternLiteral(literal: k::Term<ScalarLiteral>, ty: k::Term<TypeRef>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn CheckPatternRadix(value: k::Term<Plan>) -> k::Term<Plan>;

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
                    name,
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
fn signed_zero_pattern(
    token: NegativeZero,
    k::term![PlanPatternLiteral(token, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Error("negative-pattern")
}

#[k::equation]
fn radix_pattern(
    token: RadixInteger,
    ty: TypeRef,
    k::term![PlanPatternLiteral(token, ty)]: k::Term<Plan>,
) -> k::Term<Plan> {
    CheckPatternRadix(PlanRadix(RadixTokenText(token), ty))
}

k::equations! {
    for CheckPatternRadix;
    radix_digits: (Pending::Number(value, ty)) => Pending::Number(value, ty);
    reject_signed_radix: (Pending::Negation(_, _)) => Pending::Error("negative-pattern");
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
pub fn CollectArms(arms: k::Term<ArmPlan>, solution: k::Term<Solution>) -> k::Term<Solution>;

k::equations! {
    for CollectArms;
    check_literal_arm: (PlannedArm::Literal(literal, body, rest), solution) =>
        CollectArms(rest, Collect(body, Collect(literal, solution)));
    check_catch_all: (PlannedArm::CatchAll(body, rest), solution) =>
        CollectArms(rest, Collect(body, solution));
    checked_all_arms: (PlannedArm::End(), solution) => solution;
}
