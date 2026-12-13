abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        match true {
            true => { yield(Step); },
            false => { yield(Step); },
        }
    }

    impl Step {
        fn step() {}
    }
}

fn check() {
    Holder::new().step();
}
