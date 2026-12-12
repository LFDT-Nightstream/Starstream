utxo Foo {
    main fn new() { yield(); }
    pub fn value(x: i64) {}
}
script fn example() {
    Foo::new().value(true);
}
