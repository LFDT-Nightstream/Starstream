utxo Counter {
    main fn new(initial: i64) {
        yield();
    }

    pub fn value(addend: i64) -> i64 {
        40 + addend
    }
}
