;; High UTF-16 surrogate U+DFFF is not a valid Unicode scalar value in WAT string escapes.
(module (memory 1) (data (i32.const 0) "\u{dfff}"))
