abi Hooks {
    effect Change();
    effect Reject();
    event Log(value: i64);
}

abi CounterApi {
    fn set(next: i64) -> i64;
    fn get() -> i64;
}

utxo Counter {
    storage { let mut value: i64; }

    main fn new() {
        value = 7;
        yield(CounterApi);
    }

    impl CounterApi {
        fn set(next: i64) -> i64 {
            value = disclose(next);
            value
        }

        fn get() -> i64 { value }
    }
}

script fn run(counter: Utxo) {
    if counter is CounterApi {
        emit Log(counter.set(17));
    }
    try {
        raise Change();
        emit Log(99);
    } with Change() {
        emit Log(81);
        raise Reject();
    }
}

script fn control(counter: Utxo) {
    if counter is CounterApi {
        emit Log(counter.set(17));
    }
    try {
        raise Change();
        emit Log(99);
    } with Change() {
        emit Log(81);
    }
}
