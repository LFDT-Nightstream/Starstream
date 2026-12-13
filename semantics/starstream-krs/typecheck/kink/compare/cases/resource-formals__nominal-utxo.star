utxo Counter {
    main fn new() {
        yield();
    }
}

fn probe(value: (Counter, i64)) {}
