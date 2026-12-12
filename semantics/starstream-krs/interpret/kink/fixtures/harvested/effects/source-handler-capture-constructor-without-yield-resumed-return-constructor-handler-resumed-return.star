abi Effects {
    effect Ask();
}

abi Observations {
    event Value(value: i64);
}

abi Continue {
    fn next();
}

utxo Meter {
    main fn open() {
        yield(Continue);
        try {
            raise Ask();
            return;
        } with Ask() {
            emit Value(3);
        }
        emit Value(99);
    }

    impl Continue {
        fn next() {
            resume;
        }
    }
}

test "Resumed constructor closes handler on return" {
    let meter = Meter::open();
    emit Value(5);
    meter.next();
    emit Value(7);
}
