utxo Counter {
    storage {
        let mut multiplier: i64;
    }

    main fn update(x: i64, y: i64) {
        let pub w = disclose(x + y);
        multiplier = w;
    }
}
