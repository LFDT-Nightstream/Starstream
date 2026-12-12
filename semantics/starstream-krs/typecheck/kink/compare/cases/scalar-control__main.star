utxo Stored {
    storage {
        let mut state: i64;
    }

    main fn new() {
        state = 7;
        yield();
    }
}
