(module (memory (export "item") 1 4))
(register "p")
(module (import "p" "item" (memory 2 4)))
