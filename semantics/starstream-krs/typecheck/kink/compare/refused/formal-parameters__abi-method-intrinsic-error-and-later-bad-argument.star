abi Configure {
    fn write(value: i64);
}

utxo Counter {
    storage {
        let mut n: i64;
    }
    main fn new(pub initial: i64) {
        n = initial;
        yield();
    }
    impl Configure {
        fn write(value: i64) {
            n = missing;
        }
    }
    pub fn set(pub value: i64) {
        n = value;
    }
}
script fn caller(value: i64) {
    let counter = Counter::new(value);
    counter.set(true);
}
