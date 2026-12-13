utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new() {
        count = 7;
        yield();
        count = 9;
    }

    pub fn close() {
        resume;
    }

    pub fn read() -> i64 {
        count
    }
}
