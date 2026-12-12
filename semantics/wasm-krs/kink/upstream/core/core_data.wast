;; Auto-imported from data.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (3 forms, 2 assertions/invokes).

(module
  (memory (data "\AB"))
  (data $d "\CD")
  (func (export "init")
    (memory.init $d (i32.const 0) (i32.const 0) (i32.const 1))
  )
  (func (export "load") (result i32)
    (i32.load8_u (i32.const 0))
  )
)

(invoke "init")

(assert_return (invoke "load") (i32.const 0xCD))
