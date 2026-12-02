utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update(nextCounter: i64) {
        counter = nextCounter;
        let _tmp = disclose(counter);
    }
}
