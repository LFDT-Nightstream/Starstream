;; Empty primary name with `(implements "...")` must be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "" (implements "a:b/c") (instance $i))
)
