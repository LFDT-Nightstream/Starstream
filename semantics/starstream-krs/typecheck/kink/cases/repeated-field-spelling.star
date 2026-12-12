contract;

utxo Probe {
    storage {
        let mut count: i64;
    }
    pub fn before() -> i64 {
        count
    }
    storage {
        let mut count: bool;
    }
    pub fn after() -> bool {
        count
    }
    main fn new() {
        count = true;
        yield();
    }
}
