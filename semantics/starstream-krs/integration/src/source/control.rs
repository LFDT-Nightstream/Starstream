//! Compile checked match plans for the image-backed integration machine.

use super::elaborate::{CodeResult, EmitBranch, LowerLegacyBody, LowerValue, OperandResult, Plan, ResolvedCode, ResolvedOperand};
use super::types::Substitution;
use crate::image::{AggregateType, Expression, RuntimeValue, Type, ValueType};
use k::builtin::{Bool, Int, Set, set};
pub use starstream_typecheck::control::{ArmPlan, PlannedArm};

#[k::function(partial, internal)]
pub fn LowerArms(
    arms: k::Term<ArmPlan>,
    slot: k::Term<Int>,
    ty: k::Term<ValueType>,
    seen: k::Term<Set<RuntimeValue>>,
    substitution: k::Term<Substitution>,
) -> k::Term<CodeResult>;

#[k::function(partial, internal)]
pub fn LowerLiteralArm(
    literal: k::Term<OperandResult>,
    body: k::Term<Plan>,
    rest: k::Term<ArmPlan>,
    slot: k::Term<Int>,
    ty: k::Term<ValueType>,
    seen: k::Term<Set<RuntimeValue>>,
    types: k::Term<Substitution>,
) -> k::Term<CodeResult>;

#[k::function(total, internal)]
pub fn CompletesMatch(ty: k::Term<ValueType>, seen: k::Term<Set<RuntimeValue>>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn LastArm(body: k::Term<CodeResult>, rest: k::Term<ArmPlan>) -> k::Term<CodeResult>;

k::equations! {
    for LowerArms;
    test_literal_arm: (PlannedArm::Literal(pattern, body, rest), slot, ty, seen, types) =>
        LowerLiteralArm(LowerValue(pattern, types), body, rest, slot, ty, seen, types);
    match_remaining: (PlannedArm::CatchAll(body, rest), _, _, _, types) =>
        LastArm(LowerLegacyBody(body, types), rest);
    missing_witness: (PlannedArm::End(), _, _, _, _) => ResolvedCode::Error("non-exhaustive-match");
}

k::equations! {
    for LowerLiteralArm;
    invalid_pattern_literal: (ResolvedOperand::Error(reason), _, _, _, _, _, _) =>
        ResolvedCode::Error(reason);
    #[k::requires(set::contains(value, seen))]
    duplicate_pattern: (ResolvedOperand::Operand(Expression::Constant(value)), _, _, _, _, seen, _) =>
        ResolvedCode::Error("unreachable-pattern");
    #[k::requires(!set::contains(value, seen) && CompletesMatch(ty, set::union(seen, set::item(value))))]
    covers_last_value: (ResolvedOperand::Operand(Expression::Constant(value)), body, rest, _, ty, seen, types) =>
        LastArm(LowerLegacyBody(body, types), rest);
    #[k::requires(!set::contains(value, seen) && !CompletesMatch(ty, set::union(seen, set::item(value))))]
    compare_subject: (ResolvedOperand::Operand(Expression::Constant(value)), body, rest, slot, ty, seen, types) =>
        EmitBranch(ResolvedOperand::Operand(Expression::Equal(Expression::Local(slot), Expression::Constant(value))),
            LowerLegacyBody(body, types), LowerArms(rest, slot, ty, set::union(seen, set::item(value)), types));
}

k::equations! {
    for CompletesMatch;
    covered_unit: (AggregateType::Unit(), seen) => set::size(seen) == 1;
    covered_bool: (Type::Bool(), seen) => set::size(seen) == 2;
    #[k::equation(owise)]
    integer_needs_catch_all: (_, _) => false;
}

k::equations! {
    for LastArm;
    all_values_covered: (body, PlannedArm::End()) => body;
    unreachable_literal: (_, PlannedArm::Literal(_, _, _)) => ResolvedCode::Error("unreachable-pattern");
    unreachable_wildcard: (_, PlannedArm::CatchAll(_, _)) => ResolvedCode::Error("unreachable-pattern");
}
