abi Step {
    fn step();
}

utxo Holder {
    main fn new(handle: Utxo, low: i64, high: i64) {
        let mut width: i64 = high - low;
        let pub comparison: bool = disclose((low == high) || (low <= high && high >= low));
        if handle is Step {
            width = -width;
        }
        if handle is Step {
            yield(Step);
        } else if (width > 0) {
            yield(Step);
        } else if handle is Step {
            yield(Step);
        } else {
            yield(Step);
        }
        if (comparison) {
        } else if handle is Step {
        }
        if (width < high) {
        } else if (low < high) {
        }
    }

    impl Step {
        fn step() {}
    }
}

fn check(handle: Utxo) {
    Holder::new(handle, 1, 2).step();
}
