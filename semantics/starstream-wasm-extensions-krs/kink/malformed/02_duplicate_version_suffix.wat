;; Duplicate `(version-suffix "...")` qualifier must be rejected at parse time.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (version-suffix "0.1.0") (version-suffix "0.2.0") (instance $i))
)
