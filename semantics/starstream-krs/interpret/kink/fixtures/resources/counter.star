abi Extra {
    fn special() -> i64;
}

fn add_values(left: i64, right: i64) -> i64 {
    let total = left + right;
    total
}

script fn local_branch(value: i64, increment: bool) -> i64 {
    let mut current = value;
    let updated = add_values(current, 3);
    if (increment) {
        current = current + updated;
    } else {
        current = updated;
    }
    current
}

utxo Counter {
    storage {
        let mut stored_count: i64;
    }

    main fn new(pub seed: i64) {
        let step = seed;
        stored_count = seed;
        yield();
        stored_count = disclose(stored_count + step);
        yield(Extra);
        stored_count = disclose(stored_count + step);
    }

    pub fn advance() {
        resume;
    }

    pub fn add(x: i64) -> i64 {
        stored_count = disclose(add_values(stored_count, x));
        stored_count
    }

    impl Extra {
        fn special() -> i64 {
            stored_count
        }
    }
}
