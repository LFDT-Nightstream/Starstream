utxo Counter {
    main fn new() { yield(); }
    fn secret() -> i64 { 99 }
    pub fn value() -> i64 { 42 }
}
