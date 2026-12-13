abi Effects {
    effect Ask(input: i64) -> i64;
}

abi Observations {
    event Value(value: i64);
}

abi Continue {
    fn finish();
}

utxo Meter {
    main fn open(seed: i64, stop: bool) {
        try {
            emit Value(raise Ask(seed));
            if (stop) {
                return;
            }
        } with Ask(input) {
            input + 1
        }
        yield(Continue);
        emit Value(seed + 2);
    }

    impl Continue {
        fn finish() {
            resume;
        }
    }
}
