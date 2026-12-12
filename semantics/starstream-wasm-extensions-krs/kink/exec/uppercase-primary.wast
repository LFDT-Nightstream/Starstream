(component
  (component $a)
  (instance $i (instantiate $a))
  (export "VAULT" (implements "a:b/c") (instance $i))
)
