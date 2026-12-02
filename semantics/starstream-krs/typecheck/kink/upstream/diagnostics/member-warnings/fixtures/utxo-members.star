abi Inspectable {
    fn inspect() -> i64;
    fn repeat() -> i64;
}

utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update() {
        yield();
    }

    pub fn get() -> i64 {
        disclose(counter)
    }

    fn read() -> i64 {
        disclose(counter)
    }

    impl Inspectable {
        fn inspect() -> i64 {
            disclose(counter)
        }

        fn repeat() -> i64 {
            disclose(counter)
        }
    }
}
