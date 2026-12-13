;; Primary name containing ASCII > 'z' (`~`, 126) after the first byte with `(implements "...")` must be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "a~" (implements "a:b/c") (instance $i))
)
