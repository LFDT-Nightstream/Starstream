;; Plain (non-interface) target name in `(implements "...")` must be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "vault" (implements "plain-name") (instance $i))
)
