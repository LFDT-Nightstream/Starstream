;; Cross-component `(register ...)` + `(external-id "...")` + `(implements "...")`
;; execution test, cross-checked against Wasmtime 51 (`--component-model-implements`).

(component $bank_comp
  (component $vault_comp
    (core module $m
      (func (export "read") (result i32) (i32.const 33))
    )
    (core instance $mi (instantiate $m))
    (alias core export $mi "read" (core func $cr))
    (func $r (result u32) (canon lift (core func $cr)))
    (export "read" (external-id "starstream:fn:read") (func $r))
  )
  (instance $vi (instantiate $vault_comp))
  (export "vault" (implements "starstream:bank/vault@0.1.0") (external-id "starstream:utxo:Vault") (instance $vi))
)

(register "bank")

(component $client
  (import "bank" (instance $b
    (export "vault" (implements "starstream:bank/vault@0.1.0") (instance
      (export "read" (func (result u32)))
    ))
  ))
  (alias export $b "vault" (instance $v))
  (alias export $v "read" (func $r))
  (core func $lr (canon lower (func $r)))
  (core module $wrap
    (import "env" "read" (func $read (result i32)))
    (func (export "run") (result i32)
      (i32.add (call $read) (i32.const 9)))
  )
  (core instance $env (export "read" (func $lr)))
  (core instance $wi (instantiate $wrap (with "env" (instance $env))))
  (alias core export $wi "run" (core func $crun))
  (func $run (result u32) (canon lift (core func $crun)))
  (type $rec (record (field "x" u32)))
  (export "rec-ty" (external-id "starstream:type:Rec") (type $rec))
  (instance $local_inst (export "run" (external-id "starstream:fn:run") (func $run)))
  (export "starstream:utxo/vault" (external-id "starstream:utxo:VaultRef") (instance $local_inst))
  (export "run" (external-id "") (func $run))
)

(assert_return (invoke "run") (u32.const 42))
