utxo Counter {
    storage {
        let mut count: i64;
        let mut backup: i64;
    }

    main fn new() {
        count = count + 1;
        yield();
        count = count + 2;
        yield();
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
