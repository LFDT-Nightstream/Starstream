;; Uncaught runtime trap reaches `#[k::end(refused)]`.

(module
  (func (export "div_zero") (result i32)
    (i32.div_s (i32.const 1) (i32.const 0)))
)

(invoke "div_zero")
