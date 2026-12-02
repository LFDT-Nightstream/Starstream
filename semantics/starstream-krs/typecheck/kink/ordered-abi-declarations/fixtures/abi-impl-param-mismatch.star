abi Action {
    fn consume(target: Utxo);
}
utxo Holder {
    main fn new() {
        yield(Action);
    }
    impl Action {
        fn consume(target: bool) {}
    }
}
