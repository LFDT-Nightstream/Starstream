//! Compile tuple operands for the image-backed integration machine.

use super::elaborate::{LowerValue, OperandResult, ResolvedOperand};
use super::types::Substitution;
use crate::image::{Arguments, Expression};
pub use starstream_typecheck::product::{PlannedMembers, ProductPlan};

#[k::function(partial, internal)]
pub fn LowerProduct(
    members: k::Term<ProductPlan>,
    types: k::Term<Substitution>,
) -> k::Term<OperandResult>;

#[k::function(partial, internal)]
pub fn PrependProduct(
    head: k::Term<OperandResult>,
    rest: k::Term<OperandResult>,
) -> k::Term<OperandResult>;

k::equations! {
    for LowerProduct;
    lower_member: (PlannedMembers::Member(_, value, rest), types) =>
        PrependProduct(LowerValue(value, types), LowerProduct(rest, types));
    lower_end_members: (PlannedMembers::End(), _) => ResolvedOperand::Operand(Expression::Tuple(Arguments::End()));
}

k::equations! {
    for PrependProduct;
    invalid_head_member: (ResolvedOperand::Error(reason), _) => ResolvedOperand::Error(reason);
    invalid_remaining_member: (ResolvedOperand::Operand(_), ResolvedOperand::Error(reason)) => ResolvedOperand::Error(reason);
    cons_tuple_member: (ResolvedOperand::Operand(head), ResolvedOperand::Operand(Expression::Tuple(rest))) =>
        ResolvedOperand::Operand(Expression::Tuple(Arguments::Next(head, rest)));
}
