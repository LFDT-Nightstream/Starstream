abi Effects {
    effect Outer(input: i64) -> i64;
    effect Inner(inner_value: i64) -> i64;
    event Log(value: i64);
}

test "Nested formal capture" {
    try {
        emit Log(raise Outer(11));
    } with Outer(input) {
        try {
            emit Log(raise Inner(3));
        } with Inner(inner_value) {
            input + inner_value
        }
        input
    }
}
