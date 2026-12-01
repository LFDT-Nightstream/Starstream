;; Core Wasm empty optional-section forms and multi-clause sequences.
(module $core_empty_forms
  (type (func (result i32) (result i64)))
  (import "e" "f1" (func))
  (import "e" "f2" (func $imp_empty))
  (func (import "e" "f0"))
  (func)
  (func $empty_fn)
  (table funcref (elem))
  (memory (data))
  (data)
  (data $dp_empty)
  (data (i32.const 0))
  (data $da_empty (i32.const 0))
  (data (memory 0) (i32.const 0))
  (data $dam_empty (memory 0) (i32.const 0))
  (elem (i32.const 0))
  (elem $ea_empty (i32.const 0))
  (elem (table 0) (i32.const 0))
  (elem $eat_empty (table 0) (i32.const 0))
  (elem func)
  (elem funcref)
  (@custom "empty-custom")
  (func $empty_blocks
    if nop else end
    if $l1 nop else $l1 end $l1
    (block)
    (block $fb)
    (loop)
    (loop $fl)
    (if (then))
    (if $fi (then) (else))
    call_indirect
    call_indirect 0
    return_call_indirect
    return_call_indirect 0
  )
)
