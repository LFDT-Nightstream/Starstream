abi A { fn foo(value: Utxo) -> i64; }
utxo Holder {
    main fn new() {
        yield();
    }
}
fn transfer(x: Utxo, r: Holder, flag: bool) {
    if x is A {
        let alias = if (flag) { x } else { x };
        alias.foo(r);
    }
}
