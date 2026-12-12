;; Component & instance type declarations and ascribed exports with
;; `(implements "...")` (both versioned and unversioned) and `(external-id "...")`,
;; cross-checked against Wasmtime 51 (`--component-model-implements`).

(component $type_and_ascription
  (type $vault_ty (instance
    (export "val" (func (result u32)))
  ))
  (type $top_ty (instance
    (export "v" (implements "starstream:bank/vault") (instance (type $vault_ty)))
  ))
  (type $comp_ty (component
    (import "in-v" (implements "starstream:bank/vault@1.0.0") (instance (type $vault_ty)))
    (export "out-v" (implements "starstream:bank/vault") (instance (type $vault_ty)))
  ))

  (core module $m
    (func (export "val") (result i32) (i32.const 77))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "val" (core func $cv))
  (func $val (result u32) (canon lift (core func $cv)))
  (instance $vi (export "val" (func $val)))
  (instance $top (export "v" (implements "starstream:bank/vault") (instance $vi)))

  (export $e1 "top" (implements "starstream:bank/top@0.1.0") (instance $top) (instance (type $top_ty)))
  (export "val" (external-id "starstream:test:Ascribed export value") (func $val))
)

(assert_return (invoke "val") (u32.const 77))
