utxo Foo {
    main fn new() { yield(); }
    pub fn value(pub x: i64) -> i64 { x }
    pub fn advance() { resume; }
}
