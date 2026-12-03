utxo Counter {
    storage { let mut total: i64; }
    main fn new(pub initial: i64, allowed: bool) {
        let pub (value, enabled) = disclose((initial, allowed));
        total = disclose(value);
        yield();
    }
}
