utxo Foo {
    main fn new() { yield(); }
    pub fn value() -> i64 { 1 }
}
utxo Bar {
    main fn new() { yield(); }
    pub fn value() -> bool { true }
}
script fn number() -> i64 { Foo::new().value() }
script fn boolean() -> bool { Bar::new().value() }
