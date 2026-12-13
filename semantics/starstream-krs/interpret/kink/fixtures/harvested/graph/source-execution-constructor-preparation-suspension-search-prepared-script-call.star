fn sum(left: i64, right: i64) -> i64 {
    left + right
}

script fn seed() -> i64 {
    sum(
        {
            let first = 17;
            first
        },
        {
            let second = 25;
            second
        },
    )
}

utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn open() {
        if (true) {
            let value = seed();
            count = disclose(value);
            yield();
        } else {
            yield();
        }
    }

    pub fn read() -> i64 {
        count
    }
}
