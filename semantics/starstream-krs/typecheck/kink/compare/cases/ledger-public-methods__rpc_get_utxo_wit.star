
utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new() {
        yield();
    }

    pub fn get() -> i64 {
        count
    }

    pub fn set(index: Option<i64>, transaction: Result<(i64, bool), u8>) { }
}
