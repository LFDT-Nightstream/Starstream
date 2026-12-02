utxo Foo {
    main fn new() {
        yield();
    }
    pub fn value(x: i64) -> i64 {
        x
    }
}
script fn example() -> i64 {
    Foo::new().value(42)
}
