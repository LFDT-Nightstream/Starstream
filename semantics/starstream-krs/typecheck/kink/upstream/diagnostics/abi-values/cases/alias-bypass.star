abi A { fn foo() -> i64; fn bar(x: i64); }
fn test(x: Utxo, y: Utxo, flag: bool) { if x is A { let z = x; z.foo(); z.foo(); } }
