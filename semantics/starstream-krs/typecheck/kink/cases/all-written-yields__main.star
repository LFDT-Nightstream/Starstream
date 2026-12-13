abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        yield(Step);
        while (false) {
            yield(Step);
            return;
        }
    }

    impl Step {
        fn step() {}
    }
}

fn check() {
    Holder::new().step();
}
