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
                raise Adjust();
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

test "Live method storage stays with its Counter" {
    let first = Counter::new();
    let second = Counter::new();
    emit Value(first.patch());
    emit Value(first.get());
    emit Value(second.get());
}
