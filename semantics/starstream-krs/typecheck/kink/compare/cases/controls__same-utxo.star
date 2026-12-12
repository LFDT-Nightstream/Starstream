utxo Foo {
    storage { let mut value: i64; }
    main fn new() { value = 0; yield(); }
    fn hidden(x: i64) -> i64 { value + x }
    pub fn get(x: i64) -> i64 { hidden(x) }
}
script fn invoke() -> i64 { Foo::new().get(7) }
