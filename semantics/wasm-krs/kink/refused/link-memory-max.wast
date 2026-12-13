(module (memory (export "item") 2))
(register "p")
(module (import "p" "item" (memory 1 4)))
