abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        let _: i64 = {
            yield(Step);
            2
        } << 1;
        let _: i64 = 8 >> {
            yield(Step);
            2
        };
        let _: i64 = {
            yield(Step);
            2
        } & 1;
        let _: i64 = 8 ^ {
            yield(Step);
            2
        };
        let _: i64 = {
            yield(Step);
            2
        } | 1;
        yield(Step);
    }

    impl Step {
        fn step() {}
    }
}

fn check() {
    Holder::new().step();
}
