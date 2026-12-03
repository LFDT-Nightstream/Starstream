utxo Counter {
    storage { let mut total: i64; }
    main fn new(pub initial: i64) {
        let _probe = disclose(initial);
        let initial = initial + 1;
        total = disclose(initial);
    }
}
