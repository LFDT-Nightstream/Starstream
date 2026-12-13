;; Invalid `(implements "...")` followed by `(external-id "...")` must still be refused.
(component
  (component $a)
  (instance $i (instantiate $a))
  (export "vault" (implements "plain-name") (external-id "starstream:utxo:Vault") (instance $i))
)
