fn choose(input: (Option<i64>, bool)) -> i64 {
    let first = (input);
    let alias = (first);
    let (Option::Some(value), true) = alias else { return -1; };
    value
}

abi Observations { event Value(value: i64); }
test "Observe" {
    emit Value(choose((Option::Some(37), true)));
    emit Value(choose((Option::Some(79), false)));
    emit Value(choose((Option::None, true)));
}
