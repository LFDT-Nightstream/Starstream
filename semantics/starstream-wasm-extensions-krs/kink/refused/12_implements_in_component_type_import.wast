;; `(implements "...")` on a non-instance import inside a component type must be refused.
(component
  (type $ct (component
    (import "f" (implements "a:b/c") (func))
    (export "g" (func))
  ))
)
