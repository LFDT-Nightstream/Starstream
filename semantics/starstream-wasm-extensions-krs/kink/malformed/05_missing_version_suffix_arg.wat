;; Missing string argument in `(version-suffix)` must be rejected at parse time.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (version-suffix) (instance $i))
)
