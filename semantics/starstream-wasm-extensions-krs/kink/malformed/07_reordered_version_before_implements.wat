;; Out-of-order qualifiers: `(version-suffix ...)` before `(implements ...)` must be rejected.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (version-suffix "0.1.0") (implements "a:b/c") (instance $i))
)
