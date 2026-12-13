abi Effects {
    effect Ask(value: i64) -> i64;
    event Log(value: i64);
}

test "Parameter shadow" {
    let value: i64 = 7;
    try {
        emit Log(raise Ask(11));
    } with Ask(value) {
        value
    }
    emit Log(value);
}
