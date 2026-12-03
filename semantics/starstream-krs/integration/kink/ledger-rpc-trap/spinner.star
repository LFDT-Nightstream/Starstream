
abi Spin {
    fn get() -> u64;
    fn spin();
    fn fail();
}

utxo Spinner {
    storage {
        let mut n: u64;
    }

    main fn new() {
        yield(Spin);
    }

    impl Spin {
        fn get() -> u64 {
            return n;
        }
        fn spin() {
            while (true) {}
        }
        fn fail() {
            error;
        }
    }
}

script fn create() {
    Spinner::new();
}
