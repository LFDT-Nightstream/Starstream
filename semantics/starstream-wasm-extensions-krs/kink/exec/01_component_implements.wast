;; End-to-end execution test for Starstream's Component Model `(implements "...")`
;; extern-name qualifier, cross-checked against Wasmtime 51 (`--component-model-implements`).

(component $implements_demo
  (component $vault_impl
    (core module $m
      (global $bal (mut i32) (i32.const 10))
      (func (export "deposit") (param i32) (result i32)
        (global.set $bal (i32.add (global.get $bal) (local.get 0)))
        (global.get $bal))
    )
    (core instance $mi (instantiate $m))
    (alias core export $mi "deposit" (core func $c_dep))
    (func $dep (param "amt" u32) (result u32) (canon lift (core func $c_dep)))
    (export "deposit" (func $dep))
  )

  (instance $v (instantiate $vault_impl))
  (alias export $v "deposit" (func $v_dep))

  (export "vault" (implements "starstream:bank/vault@0.1.0") (instance $v))
  (export "deposit" (func $v_dep))
)

(assert_return (invoke "deposit" (u32.const 5)) (u32.const 15))
(assert_return (invoke "deposit" (u32.const 27)) (u32.const 42))
