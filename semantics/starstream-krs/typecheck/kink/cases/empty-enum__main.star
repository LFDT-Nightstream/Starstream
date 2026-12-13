enum Never {}

utxo Stored {
    storage {
        let mut state: Never;
    }

    main fn new() {
        yield();
    }
}
