fn choose() -> i64 {
    let pair = (Option::None, Option::None);
    let mixed: (Option<bool>, Option<i64>) = pair;
    let i64s: (Option<i64>, Option<i64>) = pair;
    1
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose());
}
