;; Auto-imported from alias-region-known-imported-canonical-abi-memory.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (4 forms, 3 assertions/invokes).

(component
  (core module $M
    (memory (export "mem") 1)

    (func (export "realloc") (param i32 i32 i32 i32) (result i32)
      (i32.const 16))

    ;; The core function behind the lifted `f` below: record the length of the
    ;; string the canonical ABI transcoded into our memory.
    (func (export "f") (param i32 i32)
      (i32.store (i32.const 8) (local.get 1)))

    (func (export "set-mem")
      (i32.store (i32.const 0) (i32.const 0x1234)))

    (func (export "get-len") (result i32)
      (i32.load (i32.const 8)))
  )

  (core instance $m (instantiate $M))

  (core module $Q
    (import "" "mem" (memory 1))
    (import "" "set-mem" (func $set-mem))

    (func (export "probe-mem") (result i32)
      (i32.store (i32.const 0) (i32.const 1))
      (call $set-mem)
      (i32.load (i32.const 0)))
  )

  (core instance $q (instantiate $Q (with "" (instance $m))))

  (func (export "f") (param "s" string)
    (canon lift (core func $m "f")
      (memory (core memory $m "mem"))
      (realloc (core func $m "realloc"))))

  (func (export "get-len") (result u32)
    (canon lift (core func $m "get-len")))

  (func (export "probe-mem") (result u32)
    (canon lift (core func $q "probe-mem")))
)

(assert_return (invoke "f" (str.const "hello")))

(assert_return (invoke "get-len") (u32.const 5))

(assert_return (invoke "probe-mem") (u32.const 0x1234))
