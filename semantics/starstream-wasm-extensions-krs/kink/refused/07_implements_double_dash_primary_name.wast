;; Primary name with consecutive hyphens (`--`) and `(implements "...")` must be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "bad--name" (implements "a:b/c") (instance $i))
)
