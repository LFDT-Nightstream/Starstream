abi Step {
    fn step();
}

utxo Counter {
    main fn new() {
        yield(Step);
    }

    impl Step {
        fn step() {
            resume;
        }
    }

    pub fn advance() {
        resume;
    }

    fn helper() {
        resume;
    }
}
