;; Auto-imported from exports.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (8 forms, 6 assertions/invokes).

(module $Func
  (export "e" (func $f))
  (func $f (param $n i32) (result i32)
    (return (i32.add (local.get $n) (i32.const 1)))
  )
)

(assert_return (invoke "e" (i32.const 42)) (i32.const 43))

(assert_return (invoke $Func "e" (i32.const 42)) (i32.const 43))

(assert_return (invoke $Func "e" (i32.const 42)) (i32.const 43))

(module
  (type   (func (result i32)))
  (func   (type 0) (result i32) i32.const 42)
  (export "a" (func 0))
  (export "b" (func 0))
  (export "c" (func 0)))

(assert_return (invoke "a") (i32.const 42))

(assert_return (invoke "b") (i32.const 42))

(assert_return (invoke "c") (i32.const 42))
