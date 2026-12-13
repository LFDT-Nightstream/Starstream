;; Auto-imported from start.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (12 forms, 10 assertions/invokes).

(module
  (memory (data "A"))
  (func $inc
    (i32.store8
      (i32.const 0)
      (i32.add
        (i32.load8_u (i32.const 0))
        (i32.const 1)
      )
    )
  )
  (func $get (result i32)
    (return (i32.load8_u (i32.const 0)))
  )
  (func $main
    (call $inc)
    (call $inc)
    (call $inc)
  )

  (start $main)
  (export "inc" (func $inc))
  (export "get" (func $get))
)

(assert_return (invoke "get") (i32.const 68))

(invoke "inc")

(assert_return (invoke "get") (i32.const 69))

(invoke "inc")

(assert_return (invoke "get") (i32.const 70))

(module
  (memory (data "A"))
  (func $inc
    (i32.store8
      (i32.const 0)
      (i32.add
        (i32.load8_u (i32.const 0))
        (i32.const 1)
      )
    )
  )
  (func $get (result i32)
    (return (i32.load8_u (i32.const 0)))
  )
  (func $main
    (call $inc)
    (call $inc)
    (call $inc)
  )
  (start 2)
  (export "inc" (func $inc))
  (export "get" (func $get))
)

(assert_return (invoke "get") (i32.const 68))

(invoke "inc")

(assert_return (invoke "get") (i32.const 69))

(invoke "inc")

(assert_return (invoke "get") (i32.const 70))
