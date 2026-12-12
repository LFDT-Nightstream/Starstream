struct Flag { ready: bool }
abi Advance { fn next(); }
abi Observations { event Value(value: i64); }

utxo Holder {
    main fn new() {
        let flag = Flag { ready: false };
        let Flag { ready: true } = flag else {
            yield(Advance);
            emit Value(-7);
        };
        yield(Advance);
    }

    impl Advance {
        fn next() { resume; }
    }
}
