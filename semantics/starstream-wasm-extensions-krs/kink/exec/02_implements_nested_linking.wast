;; Nested component linking & inline instance exports with `(implements "...")`
;; and `(external-id "...")`, cross-checked against Wasmtime 51 (`--component-model-implements`).
;; Verifies runtime export/import dispatch keys on the primary extern name.

(component $implements_linking
  (component $provider
    (core module $m
      (func (export "add") (param i32 i32) (result i32)
        (i32.add (local.get 0) (local.get 1)))
    )
    (core instance $mi (instantiate $m))
    (alias core export $mi "add" (core func $c_add))
    (func $add (param "a" u32) (param "b" u32) (result u32)
      (canon lift (core func $c_add)))
    (export "add" (external-id "starstream:fn:add") (func $add))
  )

  (component $consumer
    (import "vault-in" (implements "starstream:bank/vault@0.1.0") (external-id "starstream:utxo:VaultIn") (instance $v
      (export "add" (func (param "a" u32) (param "b" u32) (result u32)))
    ))
    (alias export $v "add" (func $v_add))
    (export "compute" (external-id "starstream:test:compute") (func $v_add))
  )

  (instance $p (instantiate $provider))
  (instance $wrapped
    (export "inner-vault" (implements "starstream:bank/vault@0.1.0") (instance $p))
  )
  (alias export $wrapped "inner-vault" (instance $p2))
  (instance $c (instantiate $consumer (with "vault-in" (instance $p2))))
  (alias export $c "compute" (func $run))

  (export "my-vault" (implements "starstream:bank/vault@0.1.0") (external-id "starstream:utxo:Vault") (instance $p2))
  (export "compute" (external-id "starstream:test:top") (func $run))
)

(assert_return (invoke "compute" (u32.const 19) (u32.const 23)) (u32.const 42))
