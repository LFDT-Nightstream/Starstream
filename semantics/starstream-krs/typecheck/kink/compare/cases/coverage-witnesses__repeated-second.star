abi Effects {
    effect Ask(input: i64) -> i64;
    event Log(value: i64);
}

test "Capture slots" {
    let first: i64 = 7;
    let second: i64 = 11;
    try {
        emit Log(raise Ask(second));
    } with Ask(input) {
        input + (first + (second + second))
    }
}
