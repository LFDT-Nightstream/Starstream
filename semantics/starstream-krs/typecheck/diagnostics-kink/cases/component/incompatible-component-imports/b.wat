(component
 (import "dep" (func (result bool)))
 (core module $m (func (export "ping") (result i64) i64.const 1))
 (core instance $i (instantiate $m))
 (func $f (result s64) (canon lift (core func $i "ping")))
 (export "ping" (func $f))
)
