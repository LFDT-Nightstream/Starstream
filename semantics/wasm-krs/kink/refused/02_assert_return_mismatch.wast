;; Failing `(assert_return ...)` reaches `wasmRefused` (`check-assert-return-fail`).

(module
  (func (export "one") (result i32) (i32.const 1))
)

(assert_return (invoke "one") (i32.const 2))
