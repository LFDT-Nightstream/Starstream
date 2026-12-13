struct Payload {
    left: i64,
    right: i64,
}

abi Hooks {
    effect Measure() -> i64;
}

abi Observations {
    event Value(value: i64);
}

test "Mutable aggregate" {
    let mut payload: Payload = Payload { left: 1, right: 2 };
    try {
        payload = Payload { left: 3, right: 4 };
        emit Value(raise Measure());
    } with Measure() {
        let before = payload;
        payload = Payload { left: before.left + 10, right: before.right + 100 };
        before.left
    }
    emit Value(payload.left);
    emit Value(payload.right);
}
