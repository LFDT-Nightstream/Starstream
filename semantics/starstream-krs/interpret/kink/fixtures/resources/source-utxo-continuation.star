utxo Meter {
    storage {
        let mut count: i64;
    }

    pub fn advance() {
        resume;
    }

    main fn open(initial: i64) {
        count = disclose(initial);
        yield();
        count = count + 2;
        yield();
        count = count + 3;
    }

    pub fn tick() {
        count = count + 1;
    }

    pub fn read() -> i64 {
        count
    }
}
