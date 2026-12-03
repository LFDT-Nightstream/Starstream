utxo Counter {
    storage { let mut total: i64; }
    main fn new(pub initial: i64, pub allowed: bool, pub offset: i64) {
        let pub (first, (enabled, extra)) = (initial, (allowed, offset));
        total = disclose(first + extra);
        yield();
    }
}
