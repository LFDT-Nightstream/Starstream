abi Hooks {
    effect Change();
    effect Reject();
    event Log(value: i64);
}

abi CounterApi {
    fn set(next: i64);
    fn get() -> i64;
}

utxo Counter {
    storage { let mut value: i64; }
    main fn new() { value = 7; yield(CounterApi); }
    impl CounterApi {
        fn set(next: i64) { value = disclose(next); }
        fn get() -> i64 { value }
    }
}

script fn run() {
    try {
        raise Change();
        emit Log(99);
    } with Change() {
        let counter = Counter::new();
        counter.set(17);
        emit Log(counter.get());
        raise Reject();
    }
}
