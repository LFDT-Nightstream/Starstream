//! The integer operations in the resolved program image.

use crate::image::{EvaluatedValue, Evaluation, Integer, IntegerType};
use k::builtin::{Bool, Int, int};
pub use starstream_typed_ast::integer_bounds::{BitWidth, Minimum, Modulus};

k::sorts! { IntegerOperator; }

#[k::constructors(sort = IntegerOperator, result = k::KResult)]
pub enum Operator {
    #[k::syntax("plus")]
    Plus(),
    #[k::syntax("minus")]
    Minus(),
    #[k::syntax("times")]
    Times(),
    #[k::syntax("quotient")]
    Quotient(),
    #[k::syntax("remainder")]
    Remainder(),
    #[k::syntax("#integerBitAnd")]
    BitAnd(),
    #[k::syntax("#integerBitXor")]
    BitXor(),
    #[k::syntax("#integerBitOr")]
    BitOr(),
    #[k::syntax("#integerShiftLeft")]
    ShiftLeft(),
    #[k::syntax("#integerShiftRight")]
    ShiftRight(),
    #[k::syntax("#integerLess")]
    Less(),
    #[k::syntax("#integerLessEqual")]
    LessEqual(),
    #[k::syntax("#integerGreater")]
    Greater(),
    #[k::syntax("#integerGreaterEqual")]
    GreaterEqual(),
}

#[k::function(partial, internal)]
pub fn IntegerResult(
    value: k::Term<Int>,
    width: k::Term<IntegerType>,
    checked: k::Term<Bool>,
) -> k::Term<Evaluation>;

#[k::function(partial, internal)]
pub fn EvaluateInteger(
    operator: k::Term<IntegerOperator>,
    width: k::Term<IntegerType>,
    checked: k::Term<Bool>,
    lhs: k::Term<Evaluation>,
    rhs: k::Term<Evaluation>,
) -> k::Term<Evaluation>;

#[k::function(partial, internal)]
pub fn ApplyInteger(
    operator: k::Term<IntegerOperator>,
    width: k::Term<IntegerType>,
    checked: k::Term<Bool>,
    lhs: k::Term<Int>,
    rhs: k::Term<Int>,
) -> k::Term<Evaluation>;

#[k::function(partial, internal)]
pub fn FloorQuotient(lhs: k::Term<Int>, rhs: k::Term<Int>) -> k::Term<Int> {
    if rhs < 0 && int::rem_euclid(lhs, rhs) != 0 {
        int::div_euclid(lhs, rhs) - 1
    } else {
        int::div_euclid(lhs, rhs)
    }
}

#[k::function(total, internal)]
pub fn NativeDivisionOverflows(
    width: k::Term<IntegerType>,
    lhs: k::Term<Int>,
    rhs: k::Term<Int>,
) -> k::Term<Bool>;

k::equations! {
    for IntegerResult;
    use EvaluatedValue::*;
    #[k::requires(Modulus(width) != 0)]
    wrapping_result: (value, width, false) =>
        Value(Minimum(width) + int::rem_euclid(value - Minimum(width), Modulus(width)));
    #[k::requires(value >= Minimum(width) && value < Minimum(width) + Modulus(width))]
    checked_result: (value, width, true) => Value(value);
    #[k::requires(value < Minimum(width) || value >= Minimum(width) + Modulus(width))]
    checked_overflow: (value, width, true) => Trap();
}

k::equations! {
    for EvaluateInteger;
    use EvaluatedValue::*;
    left_trap: (_, _, _, Trap(), _) => Trap();
    right_trap: (_, _, _, Value(_), Trap()) => Trap();
}

#[k::equation]
fn evaluate_integer_pair(
    operator: IntegerOperator,
    width: IntegerType,
    checked: Bool,
    lhs: Int,
    rhs: Int,
    k::term![EvaluateInteger(
        operator,
        width,
        checked,
        EvaluatedValue::Value(lhs),
        EvaluatedValue::Value(rhs)
    )]: k::Term<Evaluation>,
) -> k::Term<Evaluation> {
    ApplyInteger(operator, width, checked, lhs, rhs)
}

k::equations! {
    for ApplyInteger;
    use Operator::*;
    use EvaluatedValue::*;
    addition: (Plus(), width, checked, lhs, rhs) => IntegerResult(lhs + rhs, width, checked);
    subtraction: (Minus(), width, checked, lhs, rhs) => IntegerResult(lhs - rhs, width, checked);
    multiplication: (Times(), width, checked, lhs, rhs) => IntegerResult(lhs * rhs, width, checked);
    less_than: (Less(), _, _, lhs, rhs) => Value(lhs < rhs);
    less_than_or_equal: (LessEqual(), _, _, lhs, rhs) => Value(lhs <= rhs);
    greater_than: (Greater(), _, _, lhs, rhs) => Value(lhs > rhs);
    greater_than_or_equal: (GreaterEqual(), _, _, lhs, rhs) => Value(lhs >= rhs);
    division_by_zero: (Quotient(), _, _, _, 0) => Trap();
    #[k::requires(rhs != 0 && NativeDivisionOverflows(width, lhs, rhs))]
    native_division_overflow: (Quotient(), width, _, lhs, rhs) => Trap();
    #[k::requires(rhs != 0 && !NativeDivisionOverflows(width, lhs, rhs))]
    division: (Quotient(), width, checked, lhs, rhs) =>
        IntegerResult(FloorQuotient(lhs, rhs), width, checked);
    remainder_by_zero: (Remainder(), _, _, _, 0) => Trap();
    #[k::requires(rhs != 0)]
    remainder: (Remainder(), _, _, lhs, rhs) => Value(lhs - FloorQuotient(lhs, rhs) * rhs);
    bit_and: (BitAnd(), width, _, lhs, rhs) => IntegerResult(int::bit_and(lhs, rhs), width, false);
    bit_xor: (BitXor(), width, _, lhs, rhs) => IntegerResult(int::bit_xor(lhs, rhs), width, false);
    bit_or: (BitOr(), width, _, lhs, rhs) => IntegerResult(int::bit_or(lhs, rhs), width, false);
    #[k::requires(rhs < 0 || rhs >= BitWidth(width))]
    checked_shift_left_oob: (ShiftLeft(), width, true, _, rhs) => Trap();
    #[k::requires(rhs >= 0 && rhs < BitWidth(width))]
    checked_shift_left: (ShiftLeft(), width, true, lhs, rhs) =>
        IntegerResult(int::shift_left(lhs, rhs), width, false);
    wrapping_shift_left: (ShiftLeft(), width, false, lhs, rhs) =>
        IntegerResult(int::shift_left(lhs, int::rem_euclid(rhs, BitWidth(width))), width, false);
    #[k::requires(rhs < 0 || rhs >= BitWidth(width))]
    checked_shift_right_oob: (ShiftRight(), width, true, _, rhs) => Trap();
    #[k::requires(rhs >= 0 && rhs < BitWidth(width))]
    checked_shift_right: (ShiftRight(), width, true, lhs, rhs) =>
        Value(int::shift_right(lhs, rhs));
    wrapping_shift_right: (ShiftRight(), width, false, lhs, rhs) =>
        Value(int::shift_right(lhs, int::rem_euclid(rhs, BitWidth(width))));
}

// The compiler emits these widths' native signed div instructions. They trap
// on MIN / -1 in both modes. Smaller widths divide at i32 before narrowing.
k::equations! {
    for NativeDivisionOverflows;
    native_i32: (Integer::I32(), lhs, rhs) => lhs == -2147483648 && rhs == -1;
    native_i64: (Integer::I64(), lhs, rhs) => lhs == -9223372036854775808 && rhs == -1;
    #[k::equation(owise)]
    other_width: (_, _, _) => false;
}
