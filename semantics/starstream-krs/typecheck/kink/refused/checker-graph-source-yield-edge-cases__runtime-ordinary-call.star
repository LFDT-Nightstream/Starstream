fn identity(value: i64) -> i64 { value }

utxo Probe {
    main fn new() { yield(); }

    fn inspect() {
        let value = runtime identity(2);
    }
}
