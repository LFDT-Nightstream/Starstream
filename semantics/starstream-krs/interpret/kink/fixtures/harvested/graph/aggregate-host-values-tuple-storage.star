utxo PairBox {
    storage {
        let mut pair: (i64, (bool, u8));
    }

    main fn start() {
        yield();
    }
}
