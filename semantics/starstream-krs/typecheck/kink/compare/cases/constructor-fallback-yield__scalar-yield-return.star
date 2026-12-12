abi Advance { fn next(); }

utxo Holder {
    main fn new() {
        let true = false else {
            yield(Advance);
            return;
        };
        yield(Advance);
    }

    impl Advance {
        fn next() { resume; }
    }
}
