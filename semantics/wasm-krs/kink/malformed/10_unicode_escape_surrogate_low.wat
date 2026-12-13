;; Low UTF-16 surrogate U+D800 is not a valid Unicode scalar value in WAT string escapes.
(module (memory 1) (data (i32.const 0) "\u{d800}"))
