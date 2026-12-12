utxo Probe {
    main fn new() {
        count = 1;
        yield();
    }
    storage {
        let mut count: i64;
    }
}
