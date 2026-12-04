fn before() -> i64 { 2 }
abi CounterApi { fn broken(value: i64); }
utxo Counter {
    main fn kept() { yield(); }
    pub fn broken(value: i64) -> i64 { value }
    pub fn value() -> i64 { 7 }
}
fn after() -> i64 { 40 }
