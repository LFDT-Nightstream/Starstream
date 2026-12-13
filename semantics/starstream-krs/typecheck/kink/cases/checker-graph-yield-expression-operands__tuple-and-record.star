abi Step {
    fn step();
}

struct Pair {
    left: i64,
    right: i64,
}

utxo Holder {
    main fn new() {
        let mut count = 7 % 3;
        let values: (i64, i64) = (count, 2,);
        let pair = Pair { left: count, right: 3, };
        yield(Step);
    }

    impl Step {
        fn step() {}
    }
}

fn check() {
    Holder::new().step();
}
