abi Configure {
    fn write(value: i64);
}

abi Observe {
    fn read() -> i64;
}

utxo Counter {
    storage {
        let mut value: i64;
    }

    main fn new(pub initial: i64) {
        value = initial;
        yield(Configure, Observe);
    }

    impl Configure {
        fn write(pub input: i64) {
            value = input;
        }
    }

    impl Observe {
        fn read() -> i64 {
            value
        }
    }

    pub fn inspect() -> i64 {
        value
    }
}

script fn caller(handle: Utxo, input: bool) {
    if handle is Configure {
        handle.write(input);
    }
}
