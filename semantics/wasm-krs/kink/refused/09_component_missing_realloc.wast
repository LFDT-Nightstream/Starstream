;; Component lifting a `string` parameter without a `(realloc ...)` option (`cabi-alloc-no-realloc`).

(component $no_realloc
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (param i32 i32) (result i32) (local.get 1))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (param "s" string) (result u32) (canon lift (core func $cf) (memory $mem)))
  (export "f" (func $f))
)

(invoke $no_realloc "f" (str.const "hello"))
