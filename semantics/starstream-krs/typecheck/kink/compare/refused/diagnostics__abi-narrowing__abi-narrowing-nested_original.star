abi A { fn foo() -> i64; fn bar(x: i64); }
fn test(x: Utxo, y: Utxo, flag: bool) { if x is A { x.foo(); if (flag) { let z = y; if z is A { x.foo(); } } } }
