(module
  (table (export "table") 2 3 funcref)
  (memory (export "memory") 2 3)
  (global (export "number") i64 (i64.const 42)))
(register "p")
(module
  (import "p" "table" (table 1 4 funcref))
  (import "p" "memory" (memory 1 4))
  (import "p" "number" (global i64))
  (func (export "read") (result i64) global.get 0))
(assert_return (invoke "read") (i64.const 42))
