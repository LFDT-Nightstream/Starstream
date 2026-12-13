abi Hooks {
    effect Measure() -> i64;
}

abi Observations {
    event Value(value: i64);
}

test "Mutable aggregate" {
    let mut payload: (i64, i64) = (1, 2);
    try {
        payload = (3, 4);
        let before = payload;
        let (left, right) = before;
        payload = (left + 10, right + 100);
        emit Value(raise Measure());
    } with Measure() {
        3
    }
    let (left, right) = payload;
    emit Value(left);
    emit Value(right);
}
