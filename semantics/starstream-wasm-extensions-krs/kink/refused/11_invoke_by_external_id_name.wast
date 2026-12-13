;; Invoking by `(external-id "...")` instead of primary name must be refused
;; (external-id does not alias the runtime export name).
(component
  (core module $m (func (export "f") (result i32) (i32.const 7)))
  (core instance $mi (instantiate $m))
  (alias core export $mi "f" (core func $cf))
  (func $f (result u32) (canon lift (core func $cf)))
  (export "my-f" (external-id "starstream:test:my-f") (func $f))
)
(invoke "starstream:test:my-f")
