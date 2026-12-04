struct Flag { ready: bool }
abi Advance { fn next(); }

utxo Holder {
    main fn new() {
        let flag = Flag { ready: false };
        let Flag { ready: true } = flag else {
            yield(Advance);
            yield();
            return;
        };
        yield(Advance);
    }

    impl Advance {
        fn next() { resume; }
    }
}
