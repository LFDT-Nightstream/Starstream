abi Observations { event Value(value: i64); }

fn echo(input: (Option<i64>, bool)) -> (Option<i64>, bool) {
    emit Value(10);
    input
}

fn choose(input: (Option<i64>, bool)) -> i64 {
    let alias = echo(input);
    let (Option::Some(value), true) = alias else { return -1; };
    value
}

test "Observe" {
    emit Value(choose((Option::Some(37), true)));
    emit Value(choose((Option::Some(79), false)));
    emit Value(choose((Option::None, true)));
}
