;; Regression suite for Core Wasm bugs 1, 3, 4, and 5 (valid boundaries):
;; - Bug 1: call_indirect / return_call_indirect type mismatch with same arity,
;;          different parameter/result value types (i32 vs i64).
;; - Bug 3: Uninitialized externref table slots return null externref (not
;;          null funcref), plus table.grow and table.copy on externref tables.
;; - Bug 4: WAT block comments with consecutive semicolons:
(;;)
(;;;)
(; note ;;)
(; multi ;;; semicolons ;;)
;; - Bug 5 (valid boundary escapes): \u{0}, \u{d7ff}, \u{e000}, \u{10ffff}.

(module
  (;;)
  (;;;)
  (; inline block comment with double semicolons ;;)

  ;; Types with identical arity (1 param, 1 result) but distinct value types
  (type $t_i32_i32 (func (param i32) (result i32)))
  (type $t_i64_i64 (func (param i64) (result i64)))
  (type $t_i32_i64 (func (param i32) (result i64)))
  (type $t_i64_i32 (func (param i64) (result i32)))

  (table $ftbl 4 funcref)
  (elem (i32.const 0) $fn_i64_i64 $fn_i32_i32 $fn_i32_i64 $fn_i64_i32)

  (func $fn_i64_i64 (type $t_i64_i64)
    (i64.add (local.get 0) (i64.const 10)))

  (func $fn_i32_i32 (type $t_i32_i32)
    (i32.add (local.get 0) (i32.const 10)))

  (func $fn_i32_i64 (type $t_i32_i64)
    (i64.extend_i32_s (local.get 0)))

  (func $fn_i64_i32 (type $t_i64_i32)
    (i32.wrap_i64 (local.get 0)))

  ;; Happy paths: matching signatures
  (func (export "ci_ok_i64") (param i64) (result i64)
    (call_indirect $ftbl (type $t_i64_i64) (local.get 0) (i32.const 0)))

  (func (export "rci_ok_i32") (param i32) (result i32)
    (return_call_indirect $ftbl (type $t_i32_i32) (local.get 0) (i32.const 1)))

  ;; Bug 1: Same arity (1 -> 1), both param and result types differ (i64->i64 called as i32->i32)
  (func (export "ci_mismatch_both") (param i32) (result i32)
    (call_indirect $ftbl (type $t_i32_i32) (local.get 0) (i32.const 0)))

  (func (export "rci_mismatch_both") (param i32) (result i32)
    (return_call_indirect $ftbl (type $t_i32_i32) (local.get 0) (i32.const 0)))

  ;; Bug 1: Same param type (i32), different result type (i32->i64 called as i32->i32)
  (func (export "ci_mismatch_res") (param i32) (result i32)
    (call_indirect $ftbl (type $t_i32_i32) (local.get 0) (i32.const 2)))

  (func (export "rci_mismatch_res") (param i32) (result i32)
    (return_call_indirect $ftbl (type $t_i32_i32) (local.get 0) (i32.const 2)))

  ;; Bug 1: Different param type (i64 vs i32), same result type (i64->i32 called as i32->i32)
  (func (export "ci_mismatch_param") (param i32) (result i32)
    (call_indirect $ftbl (type $t_i32_i32) (local.get 0) (i32.const 3)))

  (func (export "rci_mismatch_param") (param i32) (result i32)
    (return_call_indirect $ftbl (type $t_i32_i32) (local.get 0) (i32.const 3)))

  ;; Bug 3: Uninitialized externref table slots must hold null externref, not null funcref
  (table $etbl 2 4 externref)

  (func $id_extern (param externref) (result externref)
    (local.get 0))

  (func (export "ext_get_uninit") (result externref)
    (table.get $etbl (i32.const 0)))

  (func (export "ext_uninit_is_null") (result i32)
    (ref.is_null (table.get $etbl (i32.const 0))))

  (func (export "ext_pass_uninit") (result externref)
    (call $id_extern (table.get $etbl (i32.const 1))))

  (func (export "ext_pass_uninit_is_null") (result i32)
    (ref.is_null (call $id_extern (table.get $etbl (i32.const 1)))))

  (func (export "ext_grow_and_copy") (result i32 i32 externref externref)
    (local $prev i32)
    (local.set $prev (table.grow $etbl (ref.null extern) (i32.const 2)))
    (table.copy $etbl $etbl (i32.const 1) (i32.const 0) (i32.const 2))
    (local.get $prev)
    (table.size $etbl)
    (table.get $etbl (i32.const 1))
    (table.get $etbl (i32.const 3)))

  ;; Bug 5: Valid boundary Unicode scalar value escapes (\u{0}, \u{d7ff}, \u{e000}, \u{10ffff})
  (memory 1)
  (data (i32.const 0) "\u{0}\u{d7ff}\u{e000}\u{10ffff}")

  ;; Check exact UTF-8 byte encodings:
  ;;   \u{0}      -> 0x00                     (offset 0)
  ;;   \u{d7ff}   -> 0xED 0x9F 0xBF           (offsets 1..3)
  ;;   \u{e000}   -> 0xEE 0x80 0x80           (offsets 4..6)
  ;;   \u{10ffff} -> 0xF4 0x8F 0xBF 0xBF      (offsets 7..10)
  (func (export "check_unicode_boundaries") (result i32 i32 i32 i32)
    ;; byte 0 = 0x00
    (i32.load8_u (i32.const 0))
    ;; (0xED << 16) | (0x9F << 8) | 0xBF = 0xED9FBF
    (i32.or
      (i32.or
        (i32.shl (i32.load8_u (i32.const 1)) (i32.const 16))
        (i32.shl (i32.load8_u (i32.const 2)) (i32.const 8)))
      (i32.load8_u (i32.const 3)))
    ;; (0xEE << 16) | (0x80 << 8) | 0x80 = 0xEE8080
    (i32.or
      (i32.or
        (i32.shl (i32.load8_u (i32.const 4)) (i32.const 16))
        (i32.shl (i32.load8_u (i32.const 5)) (i32.const 8)))
      (i32.load8_u (i32.const 6)))
    ;; (0xF4 << 24) | (0x8F << 16) | (0xBF << 8) | 0xBF = 0xF48FBFBF
    (i32.or
      (i32.or
        (i32.shl (i32.load8_u (i32.const 7)) (i32.const 24))
        (i32.shl (i32.load8_u (i32.const 8)) (i32.const 16)))
      (i32.or
        (i32.shl (i32.load8_u (i32.const 9)) (i32.const 8))
        (i32.load8_u (i32.const 10)))))
)

;; Bug 1 assertions
(assert_return (invoke "ci_ok_i64" (i64.const 32)) (i64.const 42))
(assert_return (invoke "rci_ok_i32" (i32.const 32)) (i32.const 42))
(assert_trap (invoke "ci_mismatch_both" (i32.const 1)) "indirect call type mismatch")
(assert_trap (invoke "rci_mismatch_both" (i32.const 1)) "indirect call type mismatch")
(assert_trap (invoke "ci_mismatch_res" (i32.const 1)) "indirect call type mismatch")
(assert_trap (invoke "rci_mismatch_res" (i32.const 1)) "indirect call type mismatch")
(assert_trap (invoke "ci_mismatch_param" (i32.const 1)) "indirect call type mismatch")
(assert_trap (invoke "rci_mismatch_param" (i32.const 1)) "indirect call type mismatch")

;; Bug 3 assertions
(assert_return (invoke "ext_get_uninit") (ref.null extern))
(assert_return (invoke "ext_uninit_is_null") (i32.const 1))
(assert_return (invoke "ext_pass_uninit") (ref.null extern))
(assert_return (invoke "ext_pass_uninit_is_null") (i32.const 1))
(assert_return (invoke "ext_grow_and_copy")
  (i32.const 2) (i32.const 4) (ref.null extern) (ref.null extern))

;; Bug 5 valid boundary escape assertions
(assert_return (invoke "check_unicode_boundaries")
  (i32.const 0) (i32.const 0xed9fbf) (i32.const 0xee8080) (i32.const 0xf48fbfbf))
