utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new(value: i64) {
        count = value;
    }
}
