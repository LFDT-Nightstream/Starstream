abi A { fn foo() -> i64; }
fn transfer(x: Utxo, flag: bool) {
    if x is A {
        let alias: A = if (flag) { x } else { x };
        alias.foo();
    }
}
