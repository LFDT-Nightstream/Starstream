abi B { fn foo() -> i64; }
abi A { fn foo() -> i64; }
fn test(x: Utxo) { if x is A { let value: B = x; } }
