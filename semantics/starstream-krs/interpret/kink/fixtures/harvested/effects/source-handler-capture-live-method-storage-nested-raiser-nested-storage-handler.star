abi Hooks {
    effect Adjust();
}

abi CounterApi {
    fn patch() -> i64;
    fn get() -> i64;
}

abi Observations {
    event Value(value: i64);
}

utxo Raiser {
    storage {
        let mut value: i64;
    }

    main fn open() {
        value = 7;
        emit Value(value);
        raise Adjust();
        emit Value(value);
    }
}

utxo Counter {
    storage {
        let mut value: i64;
    }

    main fn new() {
        value = 7;
        yield(CounterApi);
    }

    impl CounterApi {
        fn patch() -> i64 {
            try {
                let nested = Raiser::open();
            } with Adjust() {
                value = 17;
            }
            value
        }

        fn get() -> i64 {
            value
        }
    }
}

test "Nested raiser leaves its storage unchanged" {
    let first = Counter::new();
    emit Value(first.patch());
    emit Value(first.get());
}
