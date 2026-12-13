utxo Foo {
    main fn new() { yield(); }
    pub fn value() -> i64 { resume; }
}
