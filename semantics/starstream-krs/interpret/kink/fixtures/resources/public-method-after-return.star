abi Extra {
    fn extra();
}

abi Observations {
    event Value(value: i64);
}

utxo Counter {
    storage {
        let mut count: i64;
    }

    pub fn advance() {
        resume;
    }

    main fn new() {
        count = 10;
        yield();
    }

    pub fn add(x: i64) -> i64 {
        count = disclose(count + x);
        count
    }

    impl Extra {
        fn extra() { }
    }
}

test "Read after constructor returns" {
    let counter = Counter::new();
    counter.advance();
    emit Value(counter.add(7));
}

test "Resume after constructor returns" {
    let counter = Counter::new();
    counter.advance();
    emit Value(counter.add(7));
    counter.advance();
}
