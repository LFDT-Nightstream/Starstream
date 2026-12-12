;; Out-of-order qualifiers: `(external-id ...)` before `(version-suffix ...)` must be rejected.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (external-id "id-1") (version-suffix "0.1.0") (instance $i))
)
