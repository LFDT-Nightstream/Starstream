abi Observations {
    event Value(value: i64);
}

abi Step {
    fn step();
}

utxo Holder {
    main fn new() {
        emit Value(1);
        let _ = yield(Step);
        emit Value(3);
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
