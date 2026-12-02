
(component
  (import "a:x/l" (instance $l (export "t" (type (sub resource)))))
  (alias export $l "t" (type $t))
  (import "b:y/k" (instance $k (export "t" (type (eq $t)))))
  (alias export $k "t" (type $kt))
  (import "a:x/i" (instance (export "u" (type (eq $kt)))))
)
