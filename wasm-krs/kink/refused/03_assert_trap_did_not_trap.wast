;; `(assert_trap ...)` on a non-trapping call reaches `wasmRefused` (`assert-trap-did-not-trap`).

(module
  (func (export "ok") (result i32) (i32.const 1))
)

(assert_trap (invoke "ok") "unreachable")
