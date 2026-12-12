utxo Foo {
    main fn new() { yield(); }
    pub fn value(x: i64) -> i64 { x }
    pub fn zero() -> i64 { 0 }
}
script fn run() -> i64 { (Foo::new)().value(42) }
