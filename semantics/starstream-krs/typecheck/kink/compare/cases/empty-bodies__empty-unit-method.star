abi Action {
    fn apply();
}
utxo Holder {
    main fn new() {
        yield(Action);
    }
    impl Action {
        fn apply() {}
    }
}
