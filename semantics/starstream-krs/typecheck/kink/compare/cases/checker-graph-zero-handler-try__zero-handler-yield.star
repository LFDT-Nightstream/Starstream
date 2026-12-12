abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        try {
            yield(Step);
        }
    }

    impl Step {
        fn step() {}
    }
}

fn check() {
    Holder::new().step();
}
