;; Duplicate `(external-id "...")` qualifier must be rejected at parse time.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "v" (external-id "id-1") (external-id "id-2") (instance $i))
)
