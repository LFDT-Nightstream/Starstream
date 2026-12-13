;; Interface primary name with `(implements "...")` must be refused (primary must be kebab-name).
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "starstream:utxo/counter" (implements "starstream:abi/counter") (instance $i))
)
