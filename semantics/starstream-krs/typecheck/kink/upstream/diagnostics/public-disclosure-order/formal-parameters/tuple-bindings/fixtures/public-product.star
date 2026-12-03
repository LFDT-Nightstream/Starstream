utxo Counter {
    storage { let mut total: i64; }
    main fn new(pub initial: i64, pub allowed: bool) {
        let pub (value, enabled) = (initial, allowed);
        let _probe = disclose(enabled);
        total = disclose(value);
        yield();
    }
}
