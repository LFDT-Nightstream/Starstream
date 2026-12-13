abi A {
    fn foo() -> i64;
    fn ready() -> bool;
}

fn probe(x: Utxo, flag: bool) {
    if x is A {
        if (flag) {
            x.foo();
        } else {
            x.foo();
        }
    }
}
