;; Invoking a missing function inside an exported component sub-instance (`lookup_sub_inst_func_1_2`).

(component $c
  (component $sub
    (core module $m (func (export "ok") (result i32) (i32.const 1)))
    (core instance $mi (instantiate $m))
    (alias core export $mi "ok" (core func $f))
    (func $lf (result u32) (canon lift (core func $f)))
    (export "ok" (func $lf))
  )
  (instance $si (instantiate $sub))
  (export "math" (instance $si))
)

(invoke $c "math#missing")
