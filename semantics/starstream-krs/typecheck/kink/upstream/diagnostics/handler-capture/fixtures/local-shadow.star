abi Effects {
    effect Ask() -> i64;
    event Log(value: i64);
}

test "Local shadow" {
    let count: i64 = 2;
    try {
        emit Log(raise Ask());
    } with Ask() {
        let mut count: i64 = 5;
        count = count + 4;
        count
    }
    emit Log(count);
}
