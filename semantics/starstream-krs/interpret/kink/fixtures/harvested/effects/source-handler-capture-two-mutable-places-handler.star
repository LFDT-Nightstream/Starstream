abi Hooks {
    effect Update();
}

abi Observations {
    event Value(value: i64);
}

test "Two independent mutable places" {
    let mut first: i64 = 2;
    let mut second: i64 = 7;
    try {
        raise Update();
    } with Update() {
        second = first + second;
        first = second - first;
    }
    emit Value(first);
    emit Value(second);
}
