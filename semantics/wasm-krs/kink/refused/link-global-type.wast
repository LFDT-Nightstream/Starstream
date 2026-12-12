(module (global (export "item") i64 (i64.const 1)))
(register "p")
(module (import "p" "item" (global i32)))
