abi B { fn baz(); }
abi A { fn foo() -> i64; }
fn test(x: Utxo, y: Utxo) {
    if x is A {
        x.foo();
        if y is B {
            let view = y;
            view.baz();
        }
        x.foo();
    }
}
