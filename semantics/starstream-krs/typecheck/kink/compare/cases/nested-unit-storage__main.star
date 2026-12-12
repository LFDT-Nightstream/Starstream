utxo PairBox {
    storage {
        let mut pair: (i64, (bool, ()));
    }

    main fn start() {
        yield();
    }
}
