;; Core WebAssembly `extended-const` proposal:
;; `i32.{add,sub,mul}` and `i64.{add,sub,mul}` (folded and unfolded) combined with
;; imported immutable `global.get` inside `global`, `data`, and `elem` constant expressions.

(module $bases
  (global (export "base32") i32 (i32.const 16))
  (global (export "stride32") i32 (i32.const 4))
  (global (export "base64") i64 (i64.const 1000000000000))
  (global (export "factor64") i64 (i64.const 3))
  (global (export "tbl_off") i32 (i32.const 1))
)
(register "bases" $bases)

(module $ext_const
  (import "bases" "base32" (global $base32 i32))
  (import "bases" "stride32" (global $stride32 i32))
  (import "bases" "base64" (global $base64 i64))
  (import "bases" "factor64" (global $factor64 i64))
  (import "bases" "tbl_off" (global $tbl_off i32))

  ;; Folded nested i32 extended-const global: (16 + 4) * (4 - 1) = 60
  (global $g_i32_folded i32
    (i32.mul
      (i32.add (global.get $base32) (global.get $stride32))
      (i32.sub (global.get $stride32) (i32.const 1))))

  ;; Unfolded i32 extended-const global with 32-bit wrapping: 0x7fffffff + 1 = -2147483648
  (global $g_i32_wrap i32
    i32.const 0x7fffffff
    i32.const 1
    i32.add)

  ;; Folded nested i64 extended-const global: (1000000000000 * 3) - 7 + 2 = 2999999999995
  (global $g_i64_folded i64
    (i64.add
      (i64.sub
        (i64.mul (global.get $base64) (global.get $factor64))
        (i64.const 7))
      (i64.const 2)))

  ;; Unfolded i64 extended-const global with 64-bit wrapping: 0x7fffffffffffffff + 1 = -9223372036854775808
  (global $g_i64_wrap i64
    i64.const 0x7fffffffffffffff
    i64.const 1
    i64.add)

  (memory 1)
  ;; Folded extended-const active data offset: 16 + 4 * 2 = 24
  (data (i32.add (global.get $base32) (i32.mul (global.get $stride32) (i32.const 2))) "\2a\00\00\00")
  ;; Unfolded `(offset ...)` extended-const active data offset: 16 - 4 = 12
  (data (offset global.get $base32 global.get $stride32 i32.sub) "\63\00\00\00")

  (type $v_i32 (func (result i32)))
  (table $t 8 funcref)
  (func $f11 (result i32) (i32.const 11))
  (func $f22 (result i32) (i32.const 22))
  ;; Folded extended-const active elem offset: 1 * 2 + 1 = 3
  (elem (table $t) (i32.add (i32.mul (global.get $tbl_off) (i32.const 2)) (i32.const 1)) func $f11)
  ;; Unfolded `(offset ...)` extended-const active elem offset: 1 + 4 = 5
  (elem (table $t) (offset global.get $tbl_off global.get $stride32 i32.add) func $f22)

  (func (export "g_i32_folded") (result i32) (global.get $g_i32_folded))
  (func (export "g_i32_wrap") (result i32) (global.get $g_i32_wrap))
  (func (export "g_i64_folded") (result i64) (global.get $g_i64_folded))
  (func (export "g_i64_wrap") (result i64) (global.get $g_i64_wrap))
  (func (export "load_at") (param i32) (result i32) (i32.load (local.get 0)))
  (func (export "call_tbl") (param i32) (result i32)
    (call_indirect $t (type $v_i32) (local.get 0)))
)

(assert_return (invoke $ext_const "g_i32_folded") (i32.const 60))
(assert_return (invoke $ext_const "g_i32_wrap") (i32.const -2147483648))
(assert_return (invoke $ext_const "g_i64_folded") (i64.const 2999999999995))
(assert_return (invoke $ext_const "g_i64_wrap") (i64.const -9223372036854775808))
(assert_return (invoke $ext_const "load_at" (i32.const 24)) (i32.const 42))
(assert_return (invoke $ext_const "load_at" (i32.const 12)) (i32.const 99))
(assert_return (invoke $ext_const "call_tbl" (i32.const 3)) (i32.const 11))
(assert_return (invoke $ext_const "call_tbl" (i32.const 5)) (i32.const 22))
