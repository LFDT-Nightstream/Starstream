abi Read {
    fn read() -> i64;
    fn read() -> bool;
}

utxo Holder {
    main fn new() {
        yield(Read);
    }

    impl Read {
        fn read() -> bool {
            true
        }
    }
}

fn concrete() -> bool {
    Holder::new().read()
}
