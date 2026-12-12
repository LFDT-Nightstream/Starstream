abi Effects {
    effect Ask();
}

abi Observations {
    event Value(value: i64);
}

abi Advance {
    fn next();
}

utxo Meter {
    main fn open() {
        try {
            raise Ask();
            yield(Advance);
            raise Ask();
        } with Ask() {
            emit Value(3);
        }
        emit Value(7);
    }

    impl Advance {
        fn next() {
            resume;
        }
    }
}

test "Constructor suspends and resumes" {
    let meter = Meter::open();
    emit Value(5);
    meter.next();
}
