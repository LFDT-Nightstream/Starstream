script fn seed() -> i64 {
    39
}

utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn open() {
        if (true) {
            count = disclose(seed());
        }
        yield();
    }

    pub fn read() -> i64 {
        count
    }

    pub fn close() {
        resume;
    }
}
