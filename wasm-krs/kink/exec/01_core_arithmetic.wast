;; Core Wasm integer arithmetic, bitwise, sign-extension, conversions, and traps.

(module
  (func (export "arith32") (param i32 i32) (result i32)
    (i32.add
      (i32.mul (i32.sub (local.get 0) (local.get 1)) (i32.const 3))
      (i32.rem_u (local.get 0) (local.get 1))))

  (func (export "div_s32") (param i32 i32) (result i32)
    (i32.div_s (local.get 0) (local.get 1)))

  (func (export "rem_s32") (param i32 i32) (result i32)
    (i32.rem_s (local.get 0) (local.get 1)))

  (func (export "bitops32") (param i32) (result i32)
    (i32.add
      (i32.add (i32.clz (local.get 0)) (i32.ctz (local.get 0)))
      (i32.popcnt (local.get 0))))

  (func (export "rot32") (param i32 i32) (result i32)
    (i32.rotr (i32.rotl (local.get 0) (local.get 1)) (local.get 1)))

  (func (export "signext") (param i32 i64) (result i32 i64)
    (i32.add (i32.extend8_s (local.get 0)) (i32.extend16_s (local.get 0)))
    (i64.add (i64.extend8_s (local.get 1)) (i64.extend32_s (local.get 1))))

  (func (export "conv") (param i32 i64) (result i32 i64 i64)
    (i32.wrap_i64 (local.get 1))
    (i64.extend_i32_s (local.get 0))
    (i64.extend_i32_u (local.get 0)))

  (func (export "div_s64") (param i64 i64) (result i64)
    (i64.div_s (local.get 0) (local.get 1)))

  (func (export "rem_s64") (param i64 i64) (result i64)
    (i64.rem_s (local.get 0) (local.get 1)))

  (func (export "use_float") (result i32)
    (drop (f32.const 1.5))
    (i32.const 0))
)

(assert_return (invoke "arith32" (i32.const 17) (i32.const 5)) (i32.const 38))
(assert_return (invoke "div_s32" (i32.const -17) (i32.const 5)) (i32.const -3))
(assert_return (invoke "rem_s32" (i32.const -17) (i32.const 5)) (i32.const -2))
;; Wasm spec: INT32_MIN rem_s -1 == 0 (does not trap!)
(assert_return (invoke "rem_s32" (i32.const -2147483648) (i32.const -1)) (i32.const 0))
;; 0x0000_00F0 = 240: clz=24, ctz=4, popcnt=4 -> 32
(assert_return (invoke "bitops32" (i32.const 0x0000_00F0)) (i32.const 32))
(assert_return (invoke "rot32" (i32.const 0x1234_5678) (i32.const 13)) (i32.const 0x1234_5678))
;; 0x80 -> extend8_s = -128, extend16_s = 128 -> sum = 0; 0xFFFF_FFFF -> extend8_s = -1, extend32_s = -1 -> sum = -2
(assert_return (invoke "signext" (i32.const 0x80) (i64.const 0xFFFF_FFFF)) (i32.const 0) (i64.const -2))
(assert_return (invoke "conv" (i32.const -1) (i64.const 0x1_0000_002A)) (i32.const 42) (i64.const -1) (i64.const 0xFFFF_FFFF))
(assert_return (invoke "rem_s64" (i64.const -9223372036854775808) (i64.const -1)) (i64.const 0))

(assert_trap (invoke "div_s32" (i32.const 1) (i32.const 0)) "integer divide by zero")
(assert_trap (invoke "div_s32" (i32.const -2147483648) (i32.const -1)) "integer overflow")
(assert_trap (invoke "div_s64" (i64.const -9223372036854775808) (i64.const -1)) "integer overflow")
(assert_trap (invoke "use_float") "floats not supported")
