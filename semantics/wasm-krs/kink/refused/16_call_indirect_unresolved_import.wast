;; Calling an unresolved Core Wasm import indirectly via `call_indirect` (`fit_u`).

(module
  (import "missing_mod" "missing_fn" (func $f (result i32)))
  (table 1 funcref)
  (elem (i32.const 0) $f)
  (func (export "run") (result i32)
    (call_indirect (result i32) (i32.const 0)))
)

(invoke "run")
