abi A {
    fn foo() -> i64;
    fn ready() -> bool;
}

fn probe(x: Utxo, flag: bool) {
    let mut i = 0;
    while (i < 2) {
        if x is A {
            x.foo();
        }
        i = i + 1;
    }
}
