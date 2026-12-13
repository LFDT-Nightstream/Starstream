(component
  (component $a)
  (instance $i (instantiate $a))
  (export "vault" (implements "a:b/VAULT@1.0.0") (instance $i))
)
