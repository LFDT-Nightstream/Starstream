fn before() -> i64 { 2 }
abi CounterApi { fn broken(value: i64); }
utxo Counter {
    main fn kept() { yield(); }
    main fn broken(value: Missing) { yield(); }
    pub fn value() -> i64 { 7 }
}
fn after() -> i64 { 40 }
