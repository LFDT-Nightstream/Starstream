utxo Counter {
    storage { let mut total: i64; }
    main fn new(pub initial: i64, pub allowed: bool) {
        let pub mut (value, enabled) = (initial, allowed);
        value = value + 1;
        total = disclose(value);
        yield();
    }
}
