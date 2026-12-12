utxo Reader {
    main fn new() { yield(); }

    pub fn read() -> i64 { 1 }
    pub fn add(value: i64) -> i64 { value + 1 }
}

utxo Caller {
    main fn new() { yield(); }

    fn calls(value: Reader) -> i64 {
        value.add(value.read(),)
    }

    fn explicit_value() -> i64 {
        return 7;
        let later = 5;
    }

    fn explicit_unit() {
        return;
        let later = 5;
    }
}
