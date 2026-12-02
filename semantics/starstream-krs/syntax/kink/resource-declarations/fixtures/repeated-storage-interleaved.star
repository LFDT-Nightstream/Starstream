utxo Probe {
    storage {
        let mut a: i64;
    }
    main fn new() {
        a = 1;
        yield();
    }
    storage {
        let mut b: bool;
    }
    pub fn read() -> bool {
        b
    }
}
