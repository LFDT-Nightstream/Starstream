utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update(nextCounter: i64) {
        counter = disclose(disclose(nextCounter));
    }
}
