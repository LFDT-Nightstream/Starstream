utxo Holder { main fn new() { yield(); } pub fn value() -> i64 { 1 } } script fn read(h: Holder) -> i64 { disclose(h).value() }
