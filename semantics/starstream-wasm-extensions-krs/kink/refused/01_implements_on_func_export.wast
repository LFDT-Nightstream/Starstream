;; `(implements "...")` is only valid on `instance` exports/imports (Wasmtime 51).
(component
  (core module $m (func (export "f") (result i32) (i32.const 1)))
  (core instance $mi (instantiate $m))
  (alias core export $mi "f" (core func $cf))
  (func $f (result u32) (canon lift (core func $cf)))
  (export "my-f" (implements "starstream:bank/vault@0.1.0") (func $f))
)
