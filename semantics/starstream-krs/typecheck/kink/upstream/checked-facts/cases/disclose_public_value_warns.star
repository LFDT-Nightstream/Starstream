utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update() {
        counter = disclose(counter + 1);
    }
}
