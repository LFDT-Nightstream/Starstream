
abi contract {
    event event(effect: i64);
    effect effect(event: i64);
}
utxo storage {
    storage { let mut storage: i64; }
    impl contract { fn event(effect: i64) {} }
}
script fn script() {}
