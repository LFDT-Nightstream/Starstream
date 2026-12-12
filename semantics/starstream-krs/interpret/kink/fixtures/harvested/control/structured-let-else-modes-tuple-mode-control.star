fn select(pub pair: (i64, bool)) -> i64 {
    let pub mut (value, true): (i64, bool) = pair else {
        return -31;
    };
    value = value + 8;
    value
}

abi Observations {
    event Value(value: i64);
}

test "Public mutable Boolean tuple let-else" {
    let pub passing = (15, true);
    let pub failing = (93, false);
    emit Value(select(passing));
    emit Value(select(failing));
}
