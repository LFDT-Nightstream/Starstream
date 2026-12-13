;; Primary name ending with a trailing hyphen (`-`) and `(implements "...")` must be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "foo-" (implements "a:b/c") (instance $i))
)
