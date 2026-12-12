abi A { fn foo() -> i64; }
fn test(x: Utxo) {
    let mut i = 0;
    if x is A {
        while (i < 2) {
            x.foo();
            x.foo();
            i = i + 1;
        }
    }
}
