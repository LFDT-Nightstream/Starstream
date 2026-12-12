;; `(implements "...")` on a non-instance inline instance export must be refused.
(component
  (core module $m (func (export "f") (result i32) (i32.const 1)))
  (core instance $mi (instantiate $m))
  (alias core export $mi "f" (core func $cf))
  (func $f (result u32) (canon lift (core func $cf)))
  (instance $top (export "f" (implements "a:b/c") (func $f)))
)
