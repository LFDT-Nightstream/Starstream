;; Calling an unresolved Core Wasm import (`enter-unresolved-func`).

(module
  (import "missing_mod" "missing_fn" (func $f (result i32)))
  (func (export "run") (result i32) (call $f))
)

(invoke "run")
