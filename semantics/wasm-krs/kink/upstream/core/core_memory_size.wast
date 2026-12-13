;; Auto-imported from memory_size.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (40 forms, 36 assertions/invokes).

(module
  (memory 0)
  (func (export "size") (result i32) (memory.size))
  (func (export "grow") (param $sz i32) (drop (memory.grow (local.get $sz))))
)

(assert_return (invoke "size") (i32.const 0))

(assert_return (invoke "grow" (i32.const 1)))

(assert_return (invoke "size") (i32.const 1))

(assert_return (invoke "grow" (i32.const 4)))

(assert_return (invoke "size") (i32.const 5))

(assert_return (invoke "grow" (i32.const 0)))

(assert_return (invoke "size") (i32.const 5))

(module
  (memory 1)
  (func (export "size") (result i32) (memory.size))
  (func (export "grow") (param $sz i32) (drop (memory.grow (local.get $sz))))
)

(assert_return (invoke "size") (i32.const 1))

(assert_return (invoke "grow" (i32.const 1)))

(assert_return (invoke "size") (i32.const 2))

(assert_return (invoke "grow" (i32.const 4)))

(assert_return (invoke "size") (i32.const 6))

(assert_return (invoke "grow" (i32.const 0)))

(assert_return (invoke "size") (i32.const 6))

(module
  (memory 0 2)
  (func (export "size") (result i32) (memory.size))
  (func (export "grow") (param $sz i32) (drop (memory.grow (local.get $sz))))
)

(assert_return (invoke "size") (i32.const 0))

(assert_return (invoke "grow" (i32.const 3)))

(assert_return (invoke "size") (i32.const 0))

(assert_return (invoke "grow" (i32.const 1)))

(assert_return (invoke "size") (i32.const 1))

(assert_return (invoke "grow" (i32.const 0)))

(assert_return (invoke "size") (i32.const 1))

(assert_return (invoke "grow" (i32.const 4)))

(assert_return (invoke "size") (i32.const 1))

(assert_return (invoke "grow" (i32.const 1)))

(assert_return (invoke "size") (i32.const 2))

(module
  (memory 3 8)
  (func (export "size") (result i32) (memory.size))
  (func (export "grow") (param $sz i32) (drop (memory.grow (local.get $sz))))
)

(assert_return (invoke "size") (i32.const 3))

(assert_return (invoke "grow" (i32.const 1)))

(assert_return (invoke "size") (i32.const 4))

(assert_return (invoke "grow" (i32.const 3)))

(assert_return (invoke "size") (i32.const 7))

(assert_return (invoke "grow" (i32.const 0)))

(assert_return (invoke "size") (i32.const 7))

(assert_return (invoke "grow" (i32.const 2)))

(assert_return (invoke "size") (i32.const 7))

(assert_return (invoke "grow" (i32.const 1)))

(assert_return (invoke "size") (i32.const 8))
