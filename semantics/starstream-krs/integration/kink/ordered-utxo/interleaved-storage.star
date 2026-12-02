utxo Probe {
    storage { let mut count: i64; }

    pub fn read() -> i64 { count }

    storage { let mut limit: i64; }

    pub fn read_limit() -> i64 { limit }

    main fn new() {
        count = 5;
        limit = 7;
        yield();
    }
}
