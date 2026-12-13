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
            return;
        } with Ask() {
            emit Value(3);
        }
        emit Value(99);
    }
}

test "Constructor return closes handler" {
    let meter = Meter::open();
}
