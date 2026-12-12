abi Advance { fn next(); }

utxo Holder {
    main fn new() {
        let true = false else {
            yield(Advance);
        };
        yield(Advance);
    }

    impl Advance {
        fn next() { resume; }
    }
}
