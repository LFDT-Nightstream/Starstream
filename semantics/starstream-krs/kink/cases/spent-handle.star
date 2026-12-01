utxo Counter {
    main fn new() {
        yield();
        yield();
        return;
    }

    pub fn advance() {
        resume;
    }
}

script fn example() {
    let counter = Counter::new();
    counter.advance();
    counter.advance();
    counter.advance();
    return;
}
