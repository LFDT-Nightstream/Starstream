utxo Counter {
    storage { let mut total: i64; }
    main fn new(pub initial: i64, pub allowed: bool, replacement: i64) {
        let pub mut (value, enabled) = (initial, allowed);
        let _probe = disclose(value);
        value = replacement;
        total = value;
    }
}
