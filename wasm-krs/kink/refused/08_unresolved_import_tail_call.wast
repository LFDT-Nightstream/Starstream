;; Tail-calling an unresolved Core Wasm import (`enter-tail-unresolved-func`).

(module
  (import "missing_mod" "missing_fn" (func $f (result i32)))
  (func (export "run") (result i32) (return_call $f))
)

(invoke "run")
