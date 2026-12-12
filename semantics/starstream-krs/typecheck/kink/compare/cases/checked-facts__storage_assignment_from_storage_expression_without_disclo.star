utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update() {
        counter = counter + 1;
    }
}
