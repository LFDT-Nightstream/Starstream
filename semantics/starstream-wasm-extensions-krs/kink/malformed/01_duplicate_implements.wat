;; Duplicate `(implements "...")` qualifier must be rejected at parse time.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (implements "a:b/c") (implements "a:b/d") (instance $i))
)
