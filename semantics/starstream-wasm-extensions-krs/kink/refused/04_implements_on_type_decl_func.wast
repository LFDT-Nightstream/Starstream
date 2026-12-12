;; `(implements "...")` on a non-instance export inside an instance type must be refused.
(component
  (type $t (instance
    (export "f" (implements "a:b/c") (func))
  ))
)
