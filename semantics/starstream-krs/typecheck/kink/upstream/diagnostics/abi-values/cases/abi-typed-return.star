abi A { fn foo() -> i64; }
fn as_abi(x: Utxo) -> A {
    if x is A { x } else { error }
}
