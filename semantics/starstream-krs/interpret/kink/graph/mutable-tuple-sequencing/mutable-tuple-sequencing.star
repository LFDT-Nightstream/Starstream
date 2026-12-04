abi Trace {
    event Mark(value: i64);
}

fn mark(value: i64) -> i64 {
    emit Mark(value);
    value
}

fn direct_value() -> i64 {
    return 42;
}

test "Terminal mutable tuple" {
    let mut (left, right) = (mark(12), mark(30));
}

test "Mutable tuple with continuation" {
    let mut (left, right) = (mark(12), mark(30));
    left = left + 1;
    emit Mark(left + right);
}

test "Direct return value" {
    emit Mark(direct_value());
}
