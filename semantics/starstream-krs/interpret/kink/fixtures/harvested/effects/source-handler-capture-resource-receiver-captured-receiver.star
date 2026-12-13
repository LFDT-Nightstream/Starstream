abi Hooks {
    effect Measure() -> i64;
}

abi CounterApi {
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
        fn get() -> i64 {
            value
        }
    }
}

test "Resource place" {
    let first = Counter::new();
    try {
        emit Value(raise Measure());
    } with Measure() {
        first.get()
    }
    emit Value(first.get());
}
