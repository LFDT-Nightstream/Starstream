(module (func (export "item") (result i32) i32.const 0))
(register "p")
(module (import "p" "item" (func (result i64))))
