;; Missing string argument in `(external-id)` must be rejected at parse time.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (external-id) (instance $i))
)
