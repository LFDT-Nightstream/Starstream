abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        yield(Step);
        while (false) {
            yield();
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
