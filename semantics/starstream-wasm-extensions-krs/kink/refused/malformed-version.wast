(component
  (component $a)
  (instance $i (instantiate $a))
  (export "vault" (implements "a:b/c@oops") (instance $i))
)
