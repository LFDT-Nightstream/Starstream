;; Primary name starting with ASCII > 'z' (`~`, 126) and `(implements "...")` must be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "~foo" (implements "a:b/c") (instance $i))
)
