//! Compatibility lowering from checked source plans into the interpreter image.

use super::control::LowerArms;
use super::product::LowerProduct;
use super::types::{Empty, ProblemReason, Resolved, Solution, Solved, Substitution};
use crate::image::{
    AggregateType, Code, EvaluatedValue, Evaluation, Expression, Instruction, IntegerType, Operand,
    ValueData, ValueType,
};
use crate::integer::{IntegerOperator, IntegerResult, Minimum, Operator};
use k::builtin::{Bool, Int, Map, set, string};
use starstream_syntax::Body;
use starstream_typed_ast::{Operation, TypedOperator};
pub use starstream_typecheck::plan::*;

k::sorts! { OperandResult; CodeResult; }

#[k::constructors(sort = OperandResult, result = k::KResult, internal)]
pub enum ResolvedOperand {
    #[k::syntax("#operand({value})")]
    Operand { value: Operand },
    #[k::syntax("#operandError({reason})")]
    Error { reason: string::String },
}

#[k::constructors(sort = CodeResult, result = k::KResult, internal)]
pub enum ResolvedCode {
    #[k::syntax("#code({body})")]
    Code { body: Code },
    #[k::syntax("#codeError({reason})")]
    Error { reason: string::String },
}

#[k::function(partial, internal)]
pub fn ElaborateBody(
    body: k::Term<Body>,
    ty: k::Term<ValueType>,
    parameters: k::Term<Map<BindingName, Binding>>,
) -> k::Term<CodeResult> {
    Finish(PlanBody(
        body,
        Destination::Returns(ty, Mode::Ordinary()),
        Lexical::Scope(parameters, set::empty()),
        1,
    ))
}

#[k::function(partial, internal)]
pub fn Finish(plan: k::Term<Plan>) -> k::Term<CodeResult> {
    LowerSolved(plan, Collect(plan, Empty()))
}

#[k::function(partial, internal)]
pub fn LowerSolved(plan: k::Term<Plan>, solution: k::Term<Solution>) -> k::Term<CodeResult>;

#[k::function(total, internal)]
pub fn LegacyTypeReason(reason: k::Term<string::String>) -> k::Term<string::String> {
    if string::eq(reason, "assignment-mismatch")
        || string::eq(reason, "return-mismatch")
        || string::eq(reason, "unary-mismatch")
        || string::eq(reason, "binary-operand-mismatch")
        || string::eq(reason, "missing-return")
        || string::eq(reason, "value-in-if-without-else")
    {
        "type-mismatch"
    } else {
        reason
    }
}

#[k::function(partial, internal)]
pub fn LowerLegacyBody(plan: k::Term<Plan>, solution: k::Term<Substitution>) -> k::Term<CodeResult>;

#[k::function(partial, internal)]
pub fn LowerValue(plan: k::Term<Plan>, solution: k::Term<Substitution>) -> k::Term<OperandResult>;

#[k::function(partial, internal)]
pub fn LowerNegation(
    plan: k::Term<Plan>,
    ty: k::Term<ValueType>,
    solution: k::Term<Substitution>,
) -> k::Term<OperandResult>;

#[k::function(partial, internal)]
pub fn Literal(value: k::Term<Int>, ty: k::Term<ValueType>) -> k::Term<OperandResult>;

#[k::function(total, internal)]
pub fn CheckedLiteral(value: k::Term<Evaluation>) -> k::Term<OperandResult>;

#[k::function(partial, internal)]
pub fn NegatedLiteral(value: k::Term<Int>, ty: k::Term<ValueType>) -> k::Term<OperandResult>;

#[k::function(partial, internal)]
pub fn NegatedValue(
    value: k::Term<OperandResult>,
    ty: k::Term<ValueType>,
) -> k::Term<OperandResult>;

#[k::function(total, internal)]
pub fn EmitReturn(value: k::Term<OperandResult>, ty: k::Term<ValueType>) -> k::Term<CodeResult>;

#[k::function(total, internal)]
pub fn EmitCheckedReturn(
    ret: k::Term<CodeResult>,
    checked: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

#[k::function(total, internal)]
pub fn EmitBranch(
    value: k::Term<OperandResult>,
    yes: k::Term<CodeResult>,
    no: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

#[k::function(total, internal)]
pub fn EmitDiscard(value: k::Term<OperandResult>, next: k::Term<CodeResult>)
-> k::Term<CodeResult>;

#[k::function(total, internal)]
pub fn EmitWrite(
    slot: k::Term<Int>,
    value: k::Term<OperandResult>,
    next: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

#[k::function(partial, internal)]
pub fn EmitArithmetic(
    op: k::Term<IntegerOperator>,
    ty: k::Term<ValueType>,
    left: k::Term<OperandResult>,
    right: k::Term<OperandResult>,
) -> k::Term<OperandResult>;

#[k::function(total, internal)]
pub fn EmitEquality(
    left: k::Term<OperandResult>,
    right: k::Term<OperandResult>,
) -> k::Term<OperandResult>;

k::equations! {
    for LowerSolved;
    invalid_source: (_, Solved::Error(problem, _)) => ResolvedCode::Error(LegacyTypeReason(ProblemReason(problem)));
    well_typed_source: (plan, Solved::Yes(types, _)) => LowerLegacyBody(plan, types);
}

k::equations! {
    for LowerLegacyBody;
    use Pending::*;
    lower_tail: (Tail(ty, value), types) => EmitReturn(LowerValue(value, types), ty);
    lower_discarded_tail: (UnusedTail(_, value), types) =>
        EmitDiscard(LowerValue(value, types), ResolvedCode::Code(Instruction::ReturnUnit()));
    lower_explicit_return: (Return(ty, value), types) => EmitReturn(LowerValue(value, types), ty);
    keep_early_return: (CheckRemainder(ret, rest), types) =>
        EmitCheckedReturn(LowerLegacyBody(ret, types), LowerLegacyBody(rest, types));
    select: (Branch(condition, yes, no), types) =>
        EmitBranch(LowerValue(condition, types), LowerLegacyBody(yes, types), LowerLegacyBody(no, types));
    select_optional: (NoElse(condition, yes, fallback), types) =>
        EmitBranch(LowerValue(condition, types), LowerLegacyBody(yes, types), LowerLegacyBody(fallback, types));
    select_arm: (Match(slot, ty, subject, arms), types) =>
        EmitWrite(slot, LowerValue(subject, types),
            LowerArms(arms, slot, Resolved(ty, types), set::empty(), types));
    choose_let_else: (LetElse(value, pattern, next, fallback), types) =>
        EmitBranch(EmitEquality(LowerValue(value, types), LowerValue(pattern, types)),
            LowerLegacyBody(next, types), LowerLegacyBody(fallback, types));
    discard: (Discard(value, next), types) =>
        EmitDiscard(LowerValue(value, types), LowerLegacyBody(next, types));
    scalar_binding: (Binding(_, slot, _, _, value, next), types) =>
        EmitWrite(slot, LowerValue(value, types), LowerLegacyBody(next, types));
    write_storage: (StorageWrite(field, _, _, value, next), types) =>
        EmitStorageWrite(field, CheckStorageDisclosure(LowerValue(value, types), PublicExpression(value)), LowerLegacyBody(next, types));
    write: (Write(slot, _, _, _, value, next), types) =>
        EmitWrite(slot, LowerValue(value, types), LowerLegacyBody(next, types));
    initialize_pattern: (Initialize(slot, value, next), types) =>
        EmitWrite(slot, LowerValue(value, types), LowerLegacyBody(next, types));
    erase_pattern_type_check: (CheckBindingType(_, _, next), types) => LowerLegacyBody(next, types);
}

k::equations! {
    for LowerValue;
    use Pending::*;
    use ResolvedOperand::Operand;
    read: (Reference(place, _, _), _) => Operand(LowerPlace(place));
    number: (Number(value, ty), types) => Literal(value, Resolved(ty, types));
    boolean: (Boolean(value, _), _) => Operand(Expression::Constant(value));
    unit: (Unit(_), _) => Operand(Expression::Constant(ValueData::Unit()));
    lower_tuple: (Tuple(members, _), types) => LowerProduct(members, types);
    lower_disclosed: (Disclosed(_, value), types) => LowerValue(value, types);
    lower_group: (Group(value), types) => LowerValue(value, types);
    negate: (Negation(ty, _, value, _), types) => LowerNegation(value, Resolved(ty, types), types);
    integer: (Arithmetic(op, ty, _, left, right), types) =>
        EmitArithmetic(LowerOperator(op), Resolved(ty, types), LowerValue(left, types), LowerValue(right, types));
    lower_equality: (Equality(_, _, left, right), types) =>
        EmitEquality(LowerValue(left, types), LowerValue(right, types));
}

k::equations! {
    for LowerNegation;
    direct_literal: (Pending::Number(value, _), ty, _) => NegatedLiteral(value, ty);
    #[k::equation(owise)]
    other_operand: (value, ty, types) => NegatedValue(LowerValue(value, types), ty);
}

#[k::equation]
fn width_bound(
    value: Int,
    width: IntegerType,
    k::term![Literal(value, width)]: k::Term<OperandResult>,
) -> k::Term<OperandResult> {
    CheckedLiteral(IntegerResult(value, width, true))
}

k::equations! {
    for CheckedLiteral;
    fits: (EvaluatedValue::Value(value)) => ResolvedOperand::Operand(Expression::Constant(value));
    out_of_range: (EvaluatedValue::Trap()) => ResolvedOperand::Error("literal-out-of-range");
}

#[k::equation]
#[k::requires(Minimum(width) < 0)]
fn negative_literal(
    value: Int,
    width: IntegerType,
    k::term![NegatedLiteral(value, width)]: k::Term<OperandResult>,
) -> k::Term<OperandResult> {
    Literal(0 - value, width)
}

#[k::equation]
#[k::requires(Minimum(width) == 0)]
fn unsigned_literal(
    width: IntegerType,
    k::term![NegatedLiteral(_, width)]: k::Term<OperandResult>,
) -> k::Term<OperandResult> {
    ResolvedOperand::Error("unsigned-negation")
}

k::equations! {
    for NegatedValue;
    operand_error: (ResolvedOperand::Error(reason), _) => ResolvedOperand::Error(reason);
}

#[k::equation]
#[k::requires(Minimum(width) < 0)]
fn negative_value(
    value: Operand,
    width: IntegerType,
    k::term![NegatedValue(ResolvedOperand::Operand(value), width)]: k::Term<OperandResult>,
) -> k::Term<OperandResult> {
    ResolvedOperand::Operand(Expression::IntegerOp(
        Operator::Minus(),
        width,
        Expression::Constant(0),
        value,
    ))
}

#[k::equation]
#[k::requires(Minimum(width) == 0)]
fn unsigned_value(
    width: IntegerType,
    k::term![NegatedValue(ResolvedOperand::Operand(_), width)]: k::Term<OperandResult>,
) -> k::Term<OperandResult> {
    ResolvedOperand::Error("unsigned-negation")
}

k::equations! {
    for EmitReturn;
    resolved_return: (ResolvedOperand::Operand(value), ty) => ResolvedCode::Code(Instruction::Return(ty, value));
    invalid_return: (ResolvedOperand::Error(reason), _) => ResolvedCode::Error(reason);
}

k::equations! {
    for EmitCheckedReturn;
    valid_remainder: (ret, ResolvedCode::Code(_)) => ret;
    invalid_remainder: (ResolvedCode::Code(_), ResolvedCode::Error(reason)) => ResolvedCode::Error(reason);
    invalid_early_return: (ResolvedCode::Error(reason), ResolvedCode::Error(_)) => ResolvedCode::Error(reason);
}

k::equations! {
    for EmitBranch;
    resolved_branch: (ResolvedOperand::Operand(value), ResolvedCode::Code(yes), ResolvedCode::Code(no)) =>
        ResolvedCode::Code(Instruction::Branch(value, yes, no));
    condition_error: (ResolvedOperand::Error(reason), _, _) => ResolvedCode::Error(reason);
    then_error: (ResolvedOperand::Operand(_), ResolvedCode::Error(reason), _) => ResolvedCode::Error(reason);
    else_error: (ResolvedOperand::Operand(_), ResolvedCode::Code(_), ResolvedCode::Error(reason)) =>
        ResolvedCode::Error(reason);
}

k::equations! {
    for EmitDiscard;
    invalid_operand: (ResolvedOperand::Error(reason), _) => ResolvedCode::Error(reason);
    invalid_tail: (ResolvedOperand::Operand(_), ResolvedCode::Error(reason)) => ResolvedCode::Error(reason);
    discard_code: (ResolvedOperand::Operand(value), ResolvedCode::Code(next)) =>
        ResolvedCode::Code(Instruction::Discard(value, next));
}

k::equations! {
    for EmitWrite;
    invalid_write_operand: (_, ResolvedOperand::Error(reason), _) => ResolvedCode::Error(reason);
    invalid_write_tail: (_, ResolvedOperand::Operand(_), ResolvedCode::Error(reason)) => ResolvedCode::Error(reason);
    write_code: (slot, ResolvedOperand::Operand(value), ResolvedCode::Code(next)) =>
        ResolvedCode::Code(Instruction::SetLocal(slot, value, next));
}

k::equations! {
    for EmitArithmetic;
    use ResolvedOperand::*;
    invalid_left: (_, _, Error(reason), _) => Error(reason);
    invalid_right: (_, _, Operand(_), Error(reason)) => Error(reason);
}

#[k::equation]
fn typed_arithmetic(
    op: IntegerOperator,
    width: IntegerType,
    lhs: Operand,
    rhs: Operand,
    k::term![EmitArithmetic(
        op,
        width,
        ResolvedOperand::Operand(lhs),
        ResolvedOperand::Operand(rhs)
    )]: k::Term<OperandResult>,
) -> k::Term<OperandResult> {
    ResolvedOperand::Operand(Expression::IntegerOp(op, width, lhs, rhs))
}

k::equations! {
    for EmitEquality;
    use ResolvedOperand::*;
    equality_left_error: (Error(reason), _) => Error(reason);
    equality_right_error: (Operand(_), Error(reason)) => Error(reason);
    equality_expression: (Operand(lhs), Operand(rhs)) => Operand(Expression::Equal(lhs, rhs));
}

#[k::function(total, internal)]
pub fn EmitStorageWrite(
    field: k::Term<string::String>,
    value: k::Term<OperandResult>,
    next: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

k::equations! {
    for EmitStorageWrite;
    invalid_field_value: (_, ResolvedOperand::Error(reason), _) => ResolvedCode::Error(reason);
    invalid_field_continuation: (_, ResolvedOperand::Operand(_), ResolvedCode::Error(reason)) => ResolvedCode::Error(reason);
    storage_write: (field, ResolvedOperand::Operand(value), ResolvedCode::Code(next)) =>
        ResolvedCode::Code(Instruction::Store(field, value, next));
}

#[k::function(total, internal)]
pub fn CheckStorageDisclosure(
    value: k::Term<OperandResult>,
    public: k::Term<Bool>,
) -> k::Term<OperandResult>;

k::equations! {
    for CheckStorageDisclosure;
    earlier_storage_error: (ResolvedOperand::Error(reason), _) => ResolvedOperand::Error(reason);
    public_operand: (ResolvedOperand::Operand(value), true) => ResolvedOperand::Operand(value);
    private_operand: (ResolvedOperand::Operand(_), false) =>
        ResolvedOperand::Error("explicit-disclosure-required");
}

#[k::function(total, internal)]
pub fn LowerPlace(place: k::Term<Place>) -> k::Term<Operand>;

k::equations! {
    for LowerPlace;
    parameter_operand: (BindingPlace::Argument(slot)) => Expression::Argument(slot);
    local_operand: (BindingPlace::Local(slot)) => Expression::Local(slot);
    storage_operand: (BindingPlace::Storage(name)) => Expression::Load(name);
    member_operand: (BindingPlace::Element(parent, _, index)) => Expression::Element(LowerPlace(parent), index);
}

#[k::function(partial, internal)]
pub fn LowerOperator(op: k::Term<TypedOperator>) -> k::Term<IntegerOperator>;

k::equations! {
    for LowerOperator;
    add_opcode: (Operation::Add()) => Operator::Plus();
    sub_opcode: (Operation::Subtract()) => Operator::Minus();
    mul_opcode: (Operation::Multiply()) => Operator::Times();
    div_opcode: (Operation::Divide()) => Operator::Quotient();
    rem_opcode: (Operation::Remainder()) => Operator::Remainder();
    bit_and_opcode: (Operation::BitAnd()) => Operator::BitAnd();
    bit_xor_opcode: (Operation::BitXor()) => Operator::BitXor();
    bit_or_opcode: (Operation::BitOr()) => Operator::BitOr();
    shl_opcode: (Operation::ShiftLeft()) => Operator::ShiftLeft();
    shr_opcode: (Operation::ShiftRight()) => Operator::ShiftRight();
}
