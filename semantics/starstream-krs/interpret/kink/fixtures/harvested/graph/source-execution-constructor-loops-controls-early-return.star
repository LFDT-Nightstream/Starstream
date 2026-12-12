utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn open() {
        count = 0;
        while (count < 2) {
            count = count + 1;
            yield();
            return;
        }
    }

    pub fn read() -> i64 {
        count
    }

    pub fn step() {
        resume;
    }
}
