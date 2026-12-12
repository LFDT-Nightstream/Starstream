(module (table (export "item") 2 4 externref))
(register "p")
(module (import "p" "item" (table 1 4 funcref)))
