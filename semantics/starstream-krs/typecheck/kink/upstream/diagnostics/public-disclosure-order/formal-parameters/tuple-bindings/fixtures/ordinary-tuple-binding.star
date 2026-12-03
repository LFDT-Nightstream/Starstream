utxo Counter {
    storage { let mut total: i64; }
    main fn new(pub initial: i64, pub allowed: bool) {
        let (value, enabled) = (initial, allowed);
        total = disclose(value);
        yield();
    }
}
