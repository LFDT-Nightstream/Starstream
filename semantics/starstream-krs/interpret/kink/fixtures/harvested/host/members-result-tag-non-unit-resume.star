utxo Meter {
    storage {
        let mut count: i64;
    }

    main fn new(interrupt: bool) {
        count = 9;
        if (interrupt) {
            error;
        }
        yield();
    }

    pub fn read() -> i64 {
        resume;
    }

    pub fn add(value: i64) -> i64 {
        count + value
    }

    pub fn interrupt() {
        error;
    }
}
