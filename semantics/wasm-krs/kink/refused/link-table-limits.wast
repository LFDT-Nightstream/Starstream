(module (table (export "item") 2 5 funcref))
(register "p")
(module (import "p" "item" (table 1 4 funcref)))
