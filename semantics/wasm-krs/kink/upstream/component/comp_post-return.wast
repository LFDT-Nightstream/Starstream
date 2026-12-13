;; Auto-imported from post-return.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (5 forms, 3 assertions/invokes).

(component
  (core module $m
    (memory (export "memory") 1)
    (func (export "get") (result i32)
      (i32.store offset=0 (i32.const 8) (i32.const 100))
      (i32.store offset=4 (i32.const 8) (i32.const 11))
      i32.const 8)
    (func (export "post") (param i32)
      (if (i32.ne (local.get 0) (i32.const 8)) (then unreachable)))
    (data (i32.const 100) "hello world")
  )
  (core instance $i (instantiate $m))

  (func (export "get") (result string)
    (canon lift
      (core func $i "get")
      (post-return (core func $i "post"))
      (memory (core memory $i "memory"))
    )
  )
)

(assert_return (invoke "get") (str.const "hello world"))

(component
  (core module $m
    (func (export "f"))
    (func (export "post") unreachable)
  )
  (core instance $i (instantiate $m))

  (func (export "f")
    (canon lift (core func $i "f") (post-return (core func $i "post"))))
)

(assert_trap (invoke "f") "unreachable")

(assert_trap (invoke "f") "cannot enter component instance")
