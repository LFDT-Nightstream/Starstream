utxo Stored {
    main fn create() {
        yield();
    }
}

script fn open() -> Stored {
    Stored::create()
}
