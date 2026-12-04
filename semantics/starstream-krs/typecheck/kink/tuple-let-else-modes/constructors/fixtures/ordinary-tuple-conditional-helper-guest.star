abi Observations { event Value(value: i64); }

fn echo(input: (Option<i64>, bool)) -> (Option<i64>, bool) {
    emit Value(10);
    input
}

fn choose(select: bool, input: (Option<i64>, bool), other: (Option<i64>, bool)) -> i64 {
    let (Option::Some(value), true) = (if (select) { echo(input) } else { echo(other) }) else { return -1; };
    value
}

test "Observe" {
    emit Value(choose(true, (Option::Some(37), true), (Option::None, true)));
    emit Value(choose(false, (Option::Some(79), true), (Option::None, true)));
}
