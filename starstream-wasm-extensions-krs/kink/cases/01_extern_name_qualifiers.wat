(component $starstream_extern_names
  (type $iface (instance))
  (type $fn (func))
  (import "starstream:utxo/counter" (implements "starstream:abi/counter") (external-id "starstream:utxo:Counter") (instance (type $iface)))
  (import "starstream:std/helper" (version-suffix "0.1.0") (func $h (type $fn)))
  (export "test2" (version-suffix "0.1.0") (external-id "starstream:test:Test") (func $h))
)
