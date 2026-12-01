utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new() {
        count = 3;
        yield();
        count = count + 9223372036854775807;
        return;
    }

    pub fn advance() {
        resume;
    }
}

script fn example() {
    let counter = Counter::new();
    counter.advance();
    return;
}
