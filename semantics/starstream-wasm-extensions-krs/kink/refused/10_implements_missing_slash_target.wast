;; Interface target missing `/iface` in `(implements "...")` must be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "vault" (implements "ns:pkg") (instance $i))
)
