(module (global (export "item") (mut i32) (i32.const 1)))
(register "p")
(module (import "p" "item" (global i32)))
