utxo Counter {
    pub main fn new() {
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
    return;
}
