utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update(nextCounter: i64) {
        let _tmp = disclose(if (true) { 1 } else { 0 });
        counter = nextCounter;
    }
}
