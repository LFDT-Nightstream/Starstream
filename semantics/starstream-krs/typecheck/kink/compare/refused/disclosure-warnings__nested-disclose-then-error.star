utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update(nextCounter: i64) {
        let _tmp = disclose(disclose(counter));
        counter = nextCounter;
    }
}
