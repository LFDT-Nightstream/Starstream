abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        let _: i64 = 8 >> {
            yield();
            2
        };
        yield(Step);
    }

    impl Step {
        fn step() {}
    }
}

fn check() {
    Holder::new().step();
}
