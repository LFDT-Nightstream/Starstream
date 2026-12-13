abi Effects {
    effect Ask();
    effect Other();
}

abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        try {} with Ask() {} with Other() {}
        yield(Step);
    }

    impl Step {
        fn step() {}
    }
}

fn check() {
    Holder::new().step();
}
