abi A {
    fn foo() -> i64;
    fn ready() -> bool;
}

fn probe(x: Utxo, flag: bool) {
    if x is A {
        if (flag) {
            x.foo();
        }
    }
    if x is A {
        x.foo();
    }
}
