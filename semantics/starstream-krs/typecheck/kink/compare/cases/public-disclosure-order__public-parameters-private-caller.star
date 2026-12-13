utxo Counter {
    storage {
        let mut n: i64;
    }
    main fn new(pub initial: i64) {
        n = initial;
        yield();
    }
    pub fn set(pub value: i64) {
        n = value;
    }
}
script fn caller(value: i64) {
    let counter = Counter::new(value);
    counter.set(value);
}
