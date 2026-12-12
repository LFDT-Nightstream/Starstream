abi A {
    fn foo() -> i64;
    fn ready() -> bool;
}

fn probe(x: Utxo, flag: bool) {
    if x is A {
        while (false) {
            x.foo();
            x.foo();
        }
    }
}
