abi Access {
    fn read() -> i64;
}
utxo Probe {
    impl Access {
        fn read() -> i64 {
            1
        }
    }
    storage {
        let mut count: i64;
    }
    main fn new() {
        yield(Access);
    }
}
