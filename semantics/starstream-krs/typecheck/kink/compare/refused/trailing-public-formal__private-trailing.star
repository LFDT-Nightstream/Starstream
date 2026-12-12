utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn open(gate: bool, initial: i64,) {
        count = initial;
        yield();
    }
}
