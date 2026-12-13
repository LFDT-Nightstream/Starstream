abi Effects {
    effect Ask() -> i64;
    event Log(value: i64);
}

test "Read after subject mutation" {
    let mut count: i64 = 1;
    try {
        count = 2;
        emit Log(raise Ask());
    } with Ask() {
        count
    }
    emit Log(count);
}
