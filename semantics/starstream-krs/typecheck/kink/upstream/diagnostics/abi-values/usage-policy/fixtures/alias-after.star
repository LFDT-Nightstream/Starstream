abi A {
    fn foo() -> i64;
    fn ready() -> bool;
}

fn probe(x: Utxo, flag: bool) {
    if x is A {
        x.foo();
        let view = x;
        view.foo();
    }
}
