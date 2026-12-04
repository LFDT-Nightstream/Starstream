fn before() -> i64 {
    2
}

utxo Counter {
    main fn kept() {
        yield();
    }
}

utxo Counter {
    main fn hidden() {
        yield();
    }
}

fn after() -> i64 {
    40
}
