;; Code point U+110000 exceeds maximum Unicode scalar value U+10FFFF.
(module (memory 1) (data (i32.const 0) "\u{110000}"))
