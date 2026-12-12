;; Component lifting `(result string)` without a `(memory ...)` option (`safe_mem_fits_2`).

(component $no_mem
  (core module $m
    (func (export "f") (result i32) (i32.const 0))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "f" (core func $cf))
  (func $f (result string) (canon lift (core func $cf)))
  (export "f" (func $f))
)

(invoke $no_mem "f")
