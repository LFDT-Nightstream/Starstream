utxo Counter {
    storage { let mut total: i64; }
    main fn new(pub initial: i64, pub allowed: bool, replacement: i64) {
        let mut (value, enabled) = (initial, allowed);
        value = replacement;
        total = disclose(value);
        yield();
    }
}
