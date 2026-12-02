utxo Foo {
    main fn new() { yield(); }
    fn hidden() {}
}
script fn example() {
    Foo::new().hidden();
}
