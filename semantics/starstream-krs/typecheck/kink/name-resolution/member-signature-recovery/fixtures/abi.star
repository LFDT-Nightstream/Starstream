fn before() -> i64 { 2 }
abi CounterApi { fn broken(value: i64); }
utxo Counter {
    main fn kept() { yield(); }
    impl CounterApi { fn broken(value: Missing) {} }
    pub fn value() -> i64 { 7 }
}
fn after() -> i64 { 40 }
