utxo Stored {
    storage {
        let mut state: Option<i64>;
    }

    main fn new() {
        state = disclose(Option::Some(7));
        yield();
    }
}
