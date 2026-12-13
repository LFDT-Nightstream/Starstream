abi A { fn foo() -> i64; }
fn use_abi(value: A) { value.foo(); value.foo(); }
fn test(x: Utxo) { if x is A { use_abi(x); } }
