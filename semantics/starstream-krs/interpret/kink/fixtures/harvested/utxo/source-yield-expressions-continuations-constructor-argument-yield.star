abi Observations {
    event Value(value: i64);
}

abi Step {
    fn step();
}

fn after(value: (), marker: i64) {
    emit Value(marker);
}

fn mark() -> i64 {
    emit Value(3);
    5
}

utxo Holder {
    main fn new() {
        emit Value(1);
        after(yield(Step), mark());
    }

    impl Step {
        fn step() {
            resume;
        }
    }
}

test "Resume constructor yield" {
    let holder = Holder::new();
    emit Value(2);
    holder.step();
    emit Value(4);
}
