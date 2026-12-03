;; Upstream Core Wasm edge cases:
;; - `br`, `return`, and `return_call` followed by dead instructions in the same block
;;   (exercising `br-unwind-instr`, `ret-unwind-instr`, `tc-unwind-instr`)
;; - `(assert_return (invoke ...) (ref.func))`
;; - explicit `align=` memargs on load/store
;; - empty typed blocks `(block (param i32) (result i32))`, empty `(if (then))` and `(if (param i32) (result i32) (then) (else))`, empty `(block)`
;; - inline `(memory (import ...) 1)`, `(table (import ...) 1 funcref)`, `(global (import ...) i32)`
;; - explicit `(type $t)` function definitions, local-only empty func, `(memory (data ""))`, signed negative hex `-0x10`

(module $provider
  (memory (export "mem") 1)
  (table (export "tbl") 2 funcref)
  (global (export "g") i32 (i32.const 100))
  (func (export "noop"))
  (func $f0 (export "f0") (result i32) (i32.const 7))
  (elem (i32.const 0) $f0)
)
(register "prov" $provider)

(module $zero_data
  (memory (export "m") (data ""))
  (func (export "sz") (result i32) (memory.size))
)
(assert_return (invoke $zero_data "sz") (i32.const 0))

(module $edge
  (type $i32_to_i32 (func (param i32) (result i32)))
  (type $void_to_i32 (func (result i32)))

  (memory (import "prov" "mem") 1)
  (table (import "prov" "tbl") 2 funcref)
  (global (import "prov" "g") i32)
  ;; Inline import + inline export of 0-param 0-result func (`biffi_es_e`, `efiit_es_e`)
  (func (export "re_noop") (import "prov" "noop"))
  ;; Inline import with type-use and no inline export (`biffi_tu`, `efiit_tu`)
  (func $imp_f0 (import "prov" "f0") (result i32))

  (func $callee (type $i32_to_i32)
    (i32.add (local.get 0) (i32.const 1)))

  ;; Local-only empty function
  (func (export "empty_locals")
    (local i32)
    (local i64))

  ;; `br` followed by trailing dead instructions (`br-unwind-instr`)
  (func (export "br_unwind") (result i32)
    (block (result i32)
      (i32.const 11)
      (br 0)
      (i32.const 999)
      (i32.add)))

  ;; `return` followed by trailing dead instructions (`ret-unwind-instr`)
  (func (export "ret_unwind") (result i32)
    (i32.const 22)
    (return)
    (i32.const 999)
    (i32.add))

  ;; `return_call` followed by trailing dead instructions (`tc-unwind-instr`)
  (func (export "tc_unwind") (param i32) (result i32)
    (local.get 0)
    (return_call $callee)
    (i32.const 999)
    (i32.add))

  ;; Empty typed block, empty untyped block, empty `if (then)`, empty typed `if (then) (else)`,
  ;; plus unfolded empty `block end`, `if end`, and `if (param i32) (result i32) else end`
  (func (export "empty_blocks") (param $x i32) (param $cond i32) (result i32)
    (block)
    (if (local.get $cond) (then))
    block
    end
    local.get $cond
    if
    end
    (local.get $x)
    (block (param i32) (result i32))
    (local.get $cond)
    (if (param i32) (result i32) (then) (else))
    local.get $cond
    if (param i32) (result i32)
    else
    end)

  ;; Explicit `align=` memargs (both with and without `offset=`)
  (func (export "mem_align") (param i32) (result i32)
    (i32.store align=4 (i32.const 16) (local.get 0))
    (i32.store offset=4 align=2 (i32.const 16) (i32.const 5))
    (i32.add
      (i32.load align=4 (i32.const 16))
      (i32.load offset=4 align=2 (i32.const 16))))

  ;; Signed negative hex constant + imported global + table call + inline-imported func
  (func (export "neg_hex_and_imports") (result i32)
    (i32.add
      (i32.add (i32.const -0x10) (global.get 0))
      (i32.add (call_indirect (type $void_to_i32) (i32.const 0)) (call $imp_f0))))

  ;; Returning a non-null `funcref`
  (elem declare func $callee)
  (func (export "get_fn") (result funcref)
    (ref.func $callee))
)

(assert_return (invoke $edge "re_noop"))
(assert_return (invoke $edge "empty_locals"))
(assert_return (invoke $edge "br_unwind") (i32.const 11))
(assert_return (invoke $edge "ret_unwind") (i32.const 22))
(assert_return (invoke $edge "tc_unwind" (i32.const 41)) (i32.const 42))
(assert_return (invoke $edge "empty_blocks" (i32.const 77) (i32.const 1)) (i32.const 77))
(assert_return (invoke $edge "empty_blocks" (i32.const 88) (i32.const 0)) (i32.const 88))
(assert_return (invoke $edge "mem_align" (i32.const 37)) (i32.const 42))
(assert_return (invoke $edge "neg_hex_and_imports") (i32.const 98))
(assert_return (invoke $edge "get_fn") (ref.func))

;; Overlapping `table.copy` with `dst > src` on distinct functions AND
;; `call_indirect` result-arity mismatch (same param count, different result count)
(module $table_overlap_and_res_arity
  (type $v_i32 (func (result i32)))
  (type $i32_v (func (param i32)))
  (type $i32_i32 (func (param i32) (result i32)))

  (table $t 4 funcref)
  (func $f10 (result i32) (i32.const 10))
  (func $f20 (result i32) (i32.const 20))
  (func $sink (param i32))
  (elem (i32.const 0) $f10 $f20 $sink)

  ;; Copy [0..2] = [$f10, $f20] to [1..3] (overlapping dst > src!):
  ;; Must produce [$f10, $f10, $f20], NOT [$f10, $f10, $f10]!
  (func (export "copy_overlap_bwd") (result i32)
    (table.copy $t $t (i32.const 1) (i32.const 0) (i32.const 2))
    (i32.add
      (i32.mul (call_indirect $t (type $v_i32) (i32.const 1)) (i32.const 100))
      (call_indirect $t (type $v_i32) (i32.const 2))))

  ;; Slot 3 holds `$sink` (1 param, 0 results); call with (1 param, 1 result) -> must trap!
  (func (export "bad_result_arity") (result i32)
    (table.set $t (i32.const 3) (ref.func $sink))
    (call_indirect $t (type $i32_i32) (i32.const 7) (i32.const 3)))
)

(assert_return (invoke $table_overlap_and_res_arity "copy_overlap_bwd") (i32.const 1020))
(assert_trap (invoke $table_overlap_and_res_arity "bad_result_arity") "indirect call type mismatch")
