utxo Counter {
    storage {
        let mut count: i64;
    }
    main fn new() {
        yield();
        return;
    }
    pub fn step() {
        resume;
    }
    pub fn peek() -> i64 {
        count
    }
}

script fn probe(flag: bool) -> i64 {
    let first = Counter::new();
    let alias = first;
    if (flag) { first.step(); } else { alias.step(); }
    0
}
