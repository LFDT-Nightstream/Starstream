;; Non-kebab (uppercase) primary name with `(implements "...")` must be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "BadName" (implements "a:b/c") (instance $i))
)
