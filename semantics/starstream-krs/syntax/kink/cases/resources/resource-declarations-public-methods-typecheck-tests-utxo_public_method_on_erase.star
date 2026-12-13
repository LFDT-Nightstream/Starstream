utxo Foo {
    main fn new() { yield(); }
    pub fn value() {}
}
script fn example(handle: Utxo) {
    handle.value();
}
