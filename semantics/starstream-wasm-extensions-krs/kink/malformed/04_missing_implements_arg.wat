;; Missing string argument in `(implements)` must be rejected at parse time.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (implements) (instance $i))
)
