utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new() {
        count = 7;
        yield();
    }
}
