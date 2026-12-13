abi A { fn foo() -> i64; }
fn transfer(x: Utxo, flag: bool) {
    if x is A {
        let alias = if (flag) { x } else { x };
        alias.foo();
    }
}
