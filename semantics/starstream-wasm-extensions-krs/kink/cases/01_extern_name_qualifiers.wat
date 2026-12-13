;; Syntax & Starstream-only qualifier corpus covering all 7 canonical
;; combinations of `(implements "...")? (version-suffix "...")? (external-id "...")?`,
;; all `CompExternDesc` instance forms, inline instance exports, and component/instance
;; type declarations. (Excluded from Wasmtime 51 compare because `version-suffix`
;; requires `cm-canon-names`, which is inactive in Wasmtime 51.)

(component $starstream_extern_names
  (type $iface (instance
    (core type (module))
    (type (record (field "x" u32)))
    (type $sub_i (instance))
    (export "plain" (instance (type $sub_i)))
    (export $named_e "impl-only" (implements "starstream:abi/sub") (instance (type $sub_i)))
  ))
  (type (component
    (core type (module))
    (type (record (field "y" u32)))
    (type $sub_c (instance))
    (import "imp-a" (implements "starstream:abi/a") (instance (type $sub_c)))
    (import $imp_n "imp-b" (implements "starstream:abi/b@0.1.0") (external-id "id:imp-b") (instance (type $sub_c)))
    (export "exp-a" (implements "starstream:abi/c") (instance (type $sub_c)))
    (export $exp_n "exp-b" (implements "starstream:abi/d@0.2.0") (version-suffix "0.2.0") (external-id "id:exp-b") (instance (type $sub_c)))
  ))
  (type $fn (func))

  ;; All 7 canonical qualifier combinations & all 6 instance extern-desc forms:
  (import "i1" (implements "starstream:abi/one") (instance (type $iface)))
  (import "i2" (implements "starstream:abi/two") (version-suffix "0.1.0") (instance $i2 (type $iface)))
  (import "i3" (implements "starstream:abi/three") (external-id "starstream:utxo:Three") (instance))
  (import "i4" (implements "starstream:abi/four") (version-suffix "0.1.0") (external-id "starstream:utxo:Four") (instance $i4))
  (import "i5" (implements "starstream:abi/five@1.0.0") (instance (export "k" (func (type $fn)))))
  (import "i6" (implements "starstream:abi/six") (instance $i6 (export "k" (func (type $fn)))))
  (import "c1" (component (export "e" (func (type $fn)))))
  (import "c2" (component $c2 (export "e" (func (type $fn)))))
  (import "starstream:std/helper" (version-suffix "0.1.0") (func $h (type $fn)))
  (import "starstream:std/eid" (external-id "starstream:std:Eid") (func $h2 (type $fn)))
  (import "starstream:std/both" (version-suffix "0.1.0") (external-id "starstream:std:Both") (func $h3 (type $fn)))

  ;; Inline instances (anonymous and named, with multi-export list)
  (instance (export "a" (implements "starstream:abi/one") (instance $i2)) (export "b" (external-id "id:b") (func $h)))
  (instance $wrap (export "a" (implements "starstream:abi/two") (instance $i4)) (export "b" (version-suffix "0.1.0") (func $h2)))

  ;; Named, ascribed, and named-ascribed exports
  (export "test2" (version-suffix "0.1.0") (external-id "starstream:test:Test") (func $h))
  (export $e_named "named-inst" (implements "starstream:abi/wrapped") (instance $wrap))
  (export "ascribed-inst" (implements "starstream:abi/ascribed") (instance $i2) (instance (type $iface)))
  (export $e_asc_named "ascribed-named" (implements "starstream:abi/ascribed-n") (external-id "id:an") (instance $i4) (instance (type $iface)))
)
