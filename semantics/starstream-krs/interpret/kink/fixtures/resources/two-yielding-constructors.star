utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn earlier() {
        yield();
        yield();
    }

    main fn later() {
        count = 7;
        yield();
    }
}
