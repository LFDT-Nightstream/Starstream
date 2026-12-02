
utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new() {
        yield();
    }

    pub fn link(other: Utxo) { }
}
