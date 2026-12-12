;; Auto-imported from align.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (3 forms, 2 assertions/invokes).

(module
  (memory 1)
  (func (export "store") (param i32 i64)
    (i64.store align=4 (local.get 0) (local.get 1))
  )
  (func (export "load") (param i32) (result i32)
    (i32.load (local.get 0))
  )
)

(assert_trap (invoke "store" (i32.const 65532) (i64.const -1)) "out of bounds memory access")

(assert_return (invoke "load" (i32.const 65532)) (i32.const 0))
