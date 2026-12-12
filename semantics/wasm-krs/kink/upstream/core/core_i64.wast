;; Auto-imported from i64.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (61 forms, 60 assertions/invokes, capped from 384).

(module
  (func (export "add") (param $x i64) (param $y i64) (result i64) (i64.add (local.get $x) (local.get $y)))
  (func (export "sub") (param $x i64) (param $y i64) (result i64) (i64.sub (local.get $x) (local.get $y)))
  (func (export "mul") (param $x i64) (param $y i64) (result i64) (i64.mul (local.get $x) (local.get $y)))
  (func (export "div_s") (param $x i64) (param $y i64) (result i64) (i64.div_s (local.get $x) (local.get $y)))
  (func (export "div_u") (param $x i64) (param $y i64) (result i64) (i64.div_u (local.get $x) (local.get $y)))
  (func (export "rem_s") (param $x i64) (param $y i64) (result i64) (i64.rem_s (local.get $x) (local.get $y)))
  (func (export "rem_u") (param $x i64) (param $y i64) (result i64) (i64.rem_u (local.get $x) (local.get $y)))
  (func (export "and") (param $x i64) (param $y i64) (result i64) (i64.and (local.get $x) (local.get $y)))
  (func (export "or") (param $x i64) (param $y i64) (result i64) (i64.or (local.get $x) (local.get $y)))
  (func (export "xor") (param $x i64) (param $y i64) (result i64) (i64.xor (local.get $x) (local.get $y)))
  (func (export "shl") (param $x i64) (param $y i64) (result i64) (i64.shl (local.get $x) (local.get $y)))
  (func (export "shr_s") (param $x i64) (param $y i64) (result i64) (i64.shr_s (local.get $x) (local.get $y)))
  (func (export "shr_u") (param $x i64) (param $y i64) (result i64) (i64.shr_u (local.get $x) (local.get $y)))
  (func (export "rotl") (param $x i64) (param $y i64) (result i64) (i64.rotl (local.get $x) (local.get $y)))
  (func (export "rotr") (param $x i64) (param $y i64) (result i64) (i64.rotr (local.get $x) (local.get $y)))
  (func (export "clz") (param $x i64) (result i64) (i64.clz (local.get $x)))
  (func (export "ctz") (param $x i64) (result i64) (i64.ctz (local.get $x)))
  (func (export "popcnt") (param $x i64) (result i64) (i64.popcnt (local.get $x)))
  (func (export "extend8_s") (param $x i64) (result i64) (i64.extend8_s (local.get $x)))
  (func (export "extend16_s") (param $x i64) (result i64) (i64.extend16_s (local.get $x)))
  (func (export "extend32_s") (param $x i64) (result i64) (i64.extend32_s (local.get $x)))
  (func (export "eqz") (param $x i64) (result i32) (i64.eqz (local.get $x)))
  (func (export "eq") (param $x i64) (param $y i64) (result i32) (i64.eq (local.get $x) (local.get $y)))
  (func (export "ne") (param $x i64) (param $y i64) (result i32) (i64.ne (local.get $x) (local.get $y)))
  (func (export "lt_s") (param $x i64) (param $y i64) (result i32) (i64.lt_s (local.get $x) (local.get $y)))
  (func (export "lt_u") (param $x i64) (param $y i64) (result i32) (i64.lt_u (local.get $x) (local.get $y)))
  (func (export "le_s") (param $x i64) (param $y i64) (result i32) (i64.le_s (local.get $x) (local.get $y)))
  (func (export "le_u") (param $x i64) (param $y i64) (result i32) (i64.le_u (local.get $x) (local.get $y)))
  (func (export "gt_s") (param $x i64) (param $y i64) (result i32) (i64.gt_s (local.get $x) (local.get $y)))
  (func (export "gt_u") (param $x i64) (param $y i64) (result i32) (i64.gt_u (local.get $x) (local.get $y)))
  (func (export "ge_s") (param $x i64) (param $y i64) (result i32) (i64.ge_s (local.get $x) (local.get $y)))
  (func (export "ge_u") (param $x i64) (param $y i64) (result i32) (i64.ge_u (local.get $x) (local.get $y)))
)

(assert_return (invoke "add" (i64.const 1) (i64.const 1)) (i64.const 2))

(assert_return (invoke "add" (i64.const 1) (i64.const 0)) (i64.const 1))

(assert_return (invoke "add" (i64.const -1) (i64.const -1)) (i64.const -2))

(assert_return (invoke "add" (i64.const -1) (i64.const 1)) (i64.const 0))

(assert_return (invoke "add" (i64.const 0x7fffffffffffffff) (i64.const 1)) (i64.const 0x8000000000000000))

(assert_return (invoke "add" (i64.const 0x8000000000000000) (i64.const -1)) (i64.const 0x7fffffffffffffff))

(assert_return (invoke "add" (i64.const 0x8000000000000000) (i64.const 0x8000000000000000)) (i64.const 0))

(assert_return (invoke "add" (i64.const 0x3fffffff) (i64.const 1)) (i64.const 0x40000000))

(assert_return (invoke "sub" (i64.const 1) (i64.const 1)) (i64.const 0))

(assert_return (invoke "sub" (i64.const 1) (i64.const 0)) (i64.const 1))

(assert_return (invoke "sub" (i64.const -1) (i64.const -1)) (i64.const 0))

(assert_return (invoke "sub" (i64.const 0x7fffffffffffffff) (i64.const -1)) (i64.const 0x8000000000000000))

(assert_return (invoke "sub" (i64.const 0x8000000000000000) (i64.const 1)) (i64.const 0x7fffffffffffffff))

(assert_return (invoke "sub" (i64.const 0x8000000000000000) (i64.const 0x8000000000000000)) (i64.const 0))

(assert_return (invoke "sub" (i64.const 0x3fffffff) (i64.const -1)) (i64.const 0x40000000))

(assert_return (invoke "mul" (i64.const 1) (i64.const 1)) (i64.const 1))

(assert_return (invoke "mul" (i64.const 1) (i64.const 0)) (i64.const 0))

(assert_return (invoke "mul" (i64.const -1) (i64.const -1)) (i64.const 1))

(assert_return (invoke "mul" (i64.const 0x1000000000000000) (i64.const 4096)) (i64.const 0))

(assert_return (invoke "mul" (i64.const 0x8000000000000000) (i64.const 0)) (i64.const 0))

(assert_return (invoke "mul" (i64.const 0x8000000000000000) (i64.const -1)) (i64.const 0x8000000000000000))

(assert_return (invoke "mul" (i64.const 0x7fffffffffffffff) (i64.const -1)) (i64.const 0x8000000000000001))

(assert_return (invoke "mul" (i64.const 0x0123456789abcdef) (i64.const 0xfedcba9876543210)) (i64.const 0x2236d88fe5618cf0))

(assert_return (invoke "mul" (i64.const 0x7fffffffffffffff) (i64.const 0x7fffffffffffffff)) (i64.const 1))

(assert_trap (invoke "div_s" (i64.const 1) (i64.const 0)) "integer divide by zero")

(assert_trap (invoke "div_s" (i64.const 0) (i64.const 0)) "integer divide by zero")

(assert_trap (invoke "div_s" (i64.const 0x8000000000000000) (i64.const -1)) "integer overflow")

(assert_trap (invoke "div_s" (i64.const 0x8000000000000000) (i64.const 0)) "integer divide by zero")

(assert_return (invoke "div_s" (i64.const 1) (i64.const 1)) (i64.const 1))

(assert_return (invoke "div_s" (i64.const 0) (i64.const 1)) (i64.const 0))

(assert_return (invoke "div_s" (i64.const 0) (i64.const -1)) (i64.const 0))

(assert_return (invoke "div_s" (i64.const -1) (i64.const -1)) (i64.const 1))

(assert_return (invoke "div_s" (i64.const 0x8000000000000000) (i64.const 2)) (i64.const 0xc000000000000000))

(assert_return (invoke "div_s" (i64.const 0x8000000000000001) (i64.const 1000)) (i64.const 0xffdf3b645a1cac09))

(assert_return (invoke "div_s" (i64.const 5) (i64.const 2)) (i64.const 2))

(assert_return (invoke "div_s" (i64.const -5) (i64.const 2)) (i64.const -2))

(assert_return (invoke "div_s" (i64.const 5) (i64.const -2)) (i64.const -2))

(assert_return (invoke "div_s" (i64.const -5) (i64.const -2)) (i64.const 2))

(assert_return (invoke "div_s" (i64.const 7) (i64.const 3)) (i64.const 2))

(assert_return (invoke "div_s" (i64.const -7) (i64.const 3)) (i64.const -2))

(assert_return (invoke "div_s" (i64.const 7) (i64.const -3)) (i64.const -2))

(assert_return (invoke "div_s" (i64.const -7) (i64.const -3)) (i64.const 2))

(assert_return (invoke "div_s" (i64.const 11) (i64.const 5)) (i64.const 2))

(assert_return (invoke "div_s" (i64.const 17) (i64.const 7)) (i64.const 2))

(assert_trap (invoke "div_u" (i64.const 1) (i64.const 0)) "integer divide by zero")

(assert_trap (invoke "div_u" (i64.const 0) (i64.const 0)) "integer divide by zero")

(assert_return (invoke "div_u" (i64.const 1) (i64.const 1)) (i64.const 1))

(assert_return (invoke "div_u" (i64.const 0) (i64.const 1)) (i64.const 0))

(assert_return (invoke "div_u" (i64.const -1) (i64.const -1)) (i64.const 1))

(assert_return (invoke "div_u" (i64.const 0x8000000000000000) (i64.const -1)) (i64.const 0))

(assert_return (invoke "div_u" (i64.const 0x8000000000000000) (i64.const 2)) (i64.const 0x4000000000000000))

(assert_return (invoke "div_u" (i64.const 0x8ff00ff00ff00ff0) (i64.const 0x100000001)) (i64.const 0x8ff00fef))

(assert_return (invoke "div_u" (i64.const 0x8000000000000001) (i64.const 1000)) (i64.const 0x20c49ba5e353f7))

(assert_return (invoke "div_u" (i64.const 5) (i64.const 2)) (i64.const 2))

(assert_return (invoke "div_u" (i64.const -5) (i64.const 2)) (i64.const 0x7ffffffffffffffd))

(assert_return (invoke "div_u" (i64.const 5) (i64.const -2)) (i64.const 0))

(assert_return (invoke "div_u" (i64.const -5) (i64.const -2)) (i64.const 0))

(assert_return (invoke "div_u" (i64.const 7) (i64.const 3)) (i64.const 2))

(assert_return (invoke "div_u" (i64.const 11) (i64.const 5)) (i64.const 2))

(assert_return (invoke "div_u" (i64.const 17) (i64.const 7)) (i64.const 2))
