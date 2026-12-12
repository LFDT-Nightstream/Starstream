utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn open(gate: bool, pub initial: i64,) {
        count = initial;
        yield();
    }
}
