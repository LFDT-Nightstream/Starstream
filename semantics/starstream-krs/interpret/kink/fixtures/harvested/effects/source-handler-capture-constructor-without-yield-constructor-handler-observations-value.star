abi Effects {
    effect Ask();
}

abi Observations {
    event Value(value: i64);
}

utxo Meter {
    main fn open() {
        try {
            raise Ask();
        } with Ask() {
            emit Value(3);
        }
    }
}

test "Constructor handler completes" {
    let meter = Meter::open();
}
