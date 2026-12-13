;; Auto-imported from simple.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (2 forms, 1 assertions/invokes).

(component
  (core module $m (func (export "")))
  (core instance $m (instantiate $m))
  (func (export "a") (canon lift (core func $m "")))
)

(assert_return (invoke "a"))
