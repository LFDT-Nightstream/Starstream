abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        while (false) {
            yield();
            return;
        }
        yield(Step);
    }

    impl Step {
        fn step() {}
    }
}

fn check() {
    Holder::new().step();
}
