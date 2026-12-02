;; Invoking a non-existent Component Model export (`invoke-comp-missing`).

(component $c
  (core module $m (func (export "ok") (result i32) (i32.const 1)))
  (core instance $mi (instantiate $m))
  (alias core export $mi "ok" (core func $f))
  (func $lf (result u32) (canon lift (core func $f)))
  (export "ok" (func $lf))
)

(invoke $c "missing-export")
