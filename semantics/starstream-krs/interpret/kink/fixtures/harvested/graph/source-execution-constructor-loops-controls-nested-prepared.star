fn below_limit(value: i64) -> bool {
    value < 2
}

utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn open() {
        count = 0;
        while (count < 3) {
            while ({
                let keep_going = below_limit(count);
                keep_going
            }) {
                count = count + 1;
                yield();
            }
            count = count + 1;
            yield();
        }
    }

    pub fn read() -> i64 {
        count
    }

    pub fn step() {
        resume;
    }
}
