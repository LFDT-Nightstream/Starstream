abi A { fn foo() -> i64; fn bar(x: i64); }
fn test(x: Utxo, y: Utxo, flag: bool) { if x is A { let a = x; let b = a; b.foo(); b.foo(); x.foo(); } }
