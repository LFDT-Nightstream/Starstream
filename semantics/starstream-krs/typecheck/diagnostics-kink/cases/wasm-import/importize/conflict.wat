(component
 (import "value" (type $value (sub resource)))
 (core module $m (func (export "f")))
 (core instance $i (instantiate $m))
 (func $f (canon lift (core func $i "f")))
 (export "value" (func $f))
)
