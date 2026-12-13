(module $a (func (export "f")))
(module (import "$a" "f" (func)))
