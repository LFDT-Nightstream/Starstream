utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn open() {
        count = 0;
        while ({
            yield();
            count < 2
        }) {
            count = count + 1;
        }
    }

    pub fn read() -> i64 {
        count
    }

    pub fn step() {
        resume;
    }
}
