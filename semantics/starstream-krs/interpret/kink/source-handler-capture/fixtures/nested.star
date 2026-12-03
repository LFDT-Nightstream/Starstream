abi Effects {
    effect Outer(input: i64) -> i64;
    effect Inner() -> i64;
    event Log(value: i64);
}

test "Nested capture" {
    let seed: i64 = 7;
    try {
        emit Log(raise Outer(11));
    } with Outer(input) {
        try {
            emit Log(raise Inner());
        } with Inner() {
            seed + input + seed
        }
        input
    }
}
