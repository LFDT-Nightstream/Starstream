abi A { fn foo() -> i64; }
fn as_abi(x: Utxo) -> A {
    if x is A { x } else { error }
}
fn invoke(x: Utxo) -> i64 {
    let aliased = as_abi(x);
    return aliased.foo();
}
