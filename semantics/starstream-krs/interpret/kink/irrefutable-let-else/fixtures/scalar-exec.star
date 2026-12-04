abi Observations {
    event Value(value: i64);
}

fn mark(code: i64) -> i64 {
    emit Value(code);
    code + 30
}

fn read_scalar() -> i64 {
    let _: i64 = mark(11) else {
        emit Value(91);
        return 0;
    };
    let _ = mark(12) else {
        emit Value(92);
        return 0;
    };
    let mut _name: i64 = mark(14) else {
        emit Value(93);
        return 0;
    };
    _name = _name - 1;
    _name
}

test "Scalar fallback stays unreachable" {
    emit Value(read_scalar());
}
