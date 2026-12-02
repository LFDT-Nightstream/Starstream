//! Select Wasm integer operations and preserve Starstream width and trapping rules.

#![allow(dead_code)]

use crate::lower::{Binary, Join, Unary};
use k::builtin::{Bool, Int, string};
use starstream_syntax::{Integer, IntegerType, PrimitiveType};
use starstream_typed_ast::{Operation, TypedOperator};

#[k::function(total, internal)]
pub fn WasmType(ty: k::Term<PrimitiveType>) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn IsSigned(width: k::Term<IntegerType>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn IsWide(width: k::Term<IntegerType>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn Minimum(width: k::Term<IntegerType>) -> k::Term<Int>;

#[k::function(total, internal)]
pub fn Maximum(width: k::Term<IntegerType>) -> k::Term<Int>;

#[k::function(partial, internal)]
pub fn ArithmeticOpcode(
    op: k::Term<TypedOperator>,
    signed: k::Term<Bool>,
    checked_wide: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn CheckNarrow(
    op: k::Term<TypedOperator>,
    width: k::Term<IntegerType>,
    checked: k::Term<Bool>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn EmitArithmetic(
    op: k::Term<TypedOperator>,
    width: k::Term<IntegerType>,
    checked: k::Term<Bool>,
    left: k::Term<string::String>,
    right: k::Term<string::String>,
) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn Widen(operand: k::Term<string::String>, signed: k::Term<Bool>) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn Narrow(
    value: k::Term<string::String>,
    width: k::Term<IntegerType>,
) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn CheckResult(
    value: k::Term<string::String>,
    width: k::Term<IntegerType>,
    signed: k::Term<Bool>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn Int64(value: k::Term<Int>) -> k::Term<string::String> {
    Unary("i64.const", string::from_int(value))
}

k::equations! {
    for WasmType;
    signed_wide: (Integer::I64()) => "i64";
    unsigned_wide: (Integer::U64()) => "i64";
    #[k::equation(owise)]
    i32_carrier: (_) => "i32";
}

k::equations! {
    for IsSigned;
    signed_i8: (Integer::I8()) => true;
    signed_i16: (Integer::I16()) => true;
    signed_i32: (Integer::I32()) => true;
    signed_i64: (Integer::I64()) => true;
    #[k::equation(owise)]
    signed_unsigned: (_) => false;
}

k::equations! {
    for IsWide;
    wide_i64: (Integer::I64()) => true;
    wide_u64: (Integer::U64()) => true;
    #[k::equation(owise)]
    wide_at_most_32: (_) => false;
}

k::equations! {
    for Minimum;
    min_i8: (Integer::I8()) => -128;
    min_i16: (Integer::I16()) => -32768;
    min_i32: (Integer::I32()) => -2147483648;
    min_i64: (Integer::I64()) => -9223372036854775808;
    #[k::equation(owise)]
    min_unsigned: (_) => 0;
}

k::equations! {
    for Maximum;
    max_i8: (Integer::I8()) => 127;
    max_u8: (Integer::U8()) => 255;
    max_i16: (Integer::I16()) => 32767;
    max_u16: (Integer::U16()) => 65535;
    max_i32: (Integer::I32()) => 2147483647;
    max_u32: (Integer::U32()) => 4294967295;
    max_i64: (Integer::I64()) => 9223372036854775807;
    max_u64: (Integer::U64()) => 18446744073709551615;
}

k::equations! {
    for ArithmeticOpcode;
    use Operation::*;
    unchecked_add: (Add(), _, false) => "i64.add";
    unchecked_sub: (Subtract(), _, false) => "i64.sub";
    unchecked_mul: (Multiply(), _, false) => "i64.mul";
    checked_i64_add: (Add(), true, true) => "call $checked-add-s";
    checked_i64_sub: (Subtract(), true, true) => "call $checked-sub-s";
    checked_i64_mul: (Multiply(), true, true) => "call $checked-mul-s";
    checked_u64_add: (Add(), false, true) => "call $checked-add-u";
    checked_u64_sub: (Subtract(), false, true) => "call $checked-sub-u";
    checked_u64_mul: (Multiply(), false, true) => "call $checked-mul-u";
    signed_div: (Divide(), true, _) => "call $floor-div";
    signed_rem: (Remainder(), true, _) => "call $floor-rem";
    unsigned_div: (Divide(), false, _) => "i64.div_u";
    unsigned_rem: (Remainder(), false, _) => "i64.rem_u";
}

k::equations! {
    for CheckNarrow;
    native_i32_div_trap: (Operation::Divide(), Integer::I32(), _) => true;
    #[k::equation(owise)]
    overflow_mode: (_, _, checked) => checked;
}

k::equations! {
    for EmitArithmetic;
    #[k::requires(IsWide(width))]
    wide: (op, width, checked, left, right) =>
        Binary(ArithmeticOpcode(op, IsSigned(width), checked), left, right);
    #[k::requires(!IsWide(width))]
    narrow: (op, width, checked, left, right) => Narrow(CheckResult(
        Binary(ArithmeticOpcode(op, IsSigned(width), false),
            Widen(left, IsSigned(width)), Widen(right, IsSigned(width))),
        width, IsSigned(width), CheckNarrow(op, width, checked)), width);
}

k::equations! {
    for Widen;
    extend_signed: (operand, true) => Unary("i64.extend_i32_s", operand);
    extend_unsigned: (operand, false) => Unary("i64.extend_i32_u", operand);
}

k::equations! {
    for Narrow;
    signed8: (value, Integer::I8()) => Unary("i32.extend8_s", Unary("i32.wrap_i64", value));
    signed16: (value, Integer::I16()) => Unary("i32.extend16_s", Unary("i32.wrap_i64", value));
    unsigned8: (value, Integer::U8()) => Binary("i32.and", Unary("i32.wrap_i64", value), "(i32.const 255)");
    unsigned16: (value, Integer::U16()) => Binary("i32.and", Unary("i32.wrap_i64", value), "(i32.const 65535)");
    #[k::equation(owise)]
    word: (value, _) => Unary("i32.wrap_i64", value);
}

k::equations! {
    for CheckResult;
    check_wrapping: (value, _, _, false) => value;
    check_signed: (value, width, true, true) =>
        Unary("call $range-s", Join(value, Int64(Minimum(width)), Int64(Maximum(width)), ""));
    check_unsigned: (value, width, false, true) =>
        Binary("call $range-u", value, Int64(Maximum(width)));
}

// These helpers take evaluated operands, so evaluating an operand may trap before
// the helper runs. All range checks operate on the exact result or detect a wrap.
#[k::function(total, internal)]
pub fn Intrinsics() -> k::Term<string::String> {
    r#"
    (func $range-s (param $r i64) (param $min i64) (param $max i64) (result i64)
      (if (i32.or (i64.lt_s (local.get $r) (local.get $min))
                  (i64.gt_s (local.get $r) (local.get $max)))
        (then unreachable))
      (local.get $r))
    (func $range-u (param $r i64) (param $max i64) (result i64)
      (if (i64.gt_u (local.get $r) (local.get $max)) (then unreachable))
      (local.get $r))
    (func $checked-add-s (param $x i64) (param $y i64) (result i64) (local $r i64)
      (local.set $r (i64.add (local.get $x) (local.get $y)))
      (if (i64.lt_s
            (i64.and (i64.xor (local.get $x) (local.get $r))
                     (i64.xor (local.get $y) (local.get $r)))
            (i64.const 0))
        (then unreachable))
      (local.get $r))
    (func $checked-sub-s (param $x i64) (param $y i64) (result i64) (local $r i64)
      (local.set $r (i64.sub (local.get $x) (local.get $y)))
      (if (i64.lt_s
            (i64.and (i64.xor (local.get $x) (local.get $y))
                     (i64.xor (local.get $x) (local.get $r)))
            (i64.const 0))
        (then unreachable))
      (local.get $r))
    (func $checked-add-u (param $x i64) (param $y i64) (result i64) (local $r i64)
      (local.set $r (i64.add (local.get $x) (local.get $y)))
      (if (i64.lt_u (local.get $r) (local.get $x)) (then unreachable))
      (local.get $r))
    (func $checked-sub-u (param $x i64) (param $y i64) (result i64)
      (if (i64.lt_u (local.get $x) (local.get $y)) (then unreachable))
      (i64.sub (local.get $x) (local.get $y)))
    (func $checked-mul-s (param $x i64) (param $y i64) (result i64) (local $r i64)
      (local.set $r (i64.mul (local.get $x) (local.get $y)))
      (if (i64.ne (local.get $y) (i64.const 0))
        (then
          (if (i64.ne (i64.div_s (local.get $r) (local.get $y)) (local.get $x))
            (then unreachable))))
      (local.get $r))
    (func $checked-mul-u (param $x i64) (param $y i64) (result i64) (local $r i64)
      (local.set $r (i64.mul (local.get $x) (local.get $y)))
      (if (i64.ne (local.get $y) (i64.const 0))
        (then
          (if (i64.ne (i64.div_u (local.get $r) (local.get $y)) (local.get $x))
            (then unreachable))))
      (local.get $r))
    (func $needs-floor (param $r i64) (param $y i64) (result i32)
      (i32.and (i64.ne (local.get $r) (i64.const 0))
               (i64.lt_s (i64.xor (local.get $r) (local.get $y)) (i64.const 0))))
    (func $floor-div (param $x i64) (param $y i64) (result i64)
      (i64.sub (i64.div_s (local.get $x) (local.get $y))
        (i64.extend_i32_u (call $needs-floor (i64.rem_s (local.get $x) (local.get $y)) (local.get $y)))))
    (func $floor-rem (param $x i64) (param $y i64) (result i64) (local $r i64)
      (local.set $r (i64.rem_s (local.get $x) (local.get $y)))
      (i64.add (local.get $r)
        (select (local.get $y) (i64.const 0) (call $needs-floor (local.get $r) (local.get $y)))))
    "#
}
