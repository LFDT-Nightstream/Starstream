(component
  (component $a)
  (instance $i (instantiate $a))
  (export "vault" (implements "a:b/c@1.2") (instance $i))
)
