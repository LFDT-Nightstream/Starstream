utxo Probe {
    main fn new() {
        yield();
    }
    storage {
        let mut count: i64;
    }
    pub fn read() -> i64 {
        count
    }
}
