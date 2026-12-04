fn select(pair: (i64, bool)) -> i64 {
    let (value, true): (i64, bool) = pair else {
        return -17;
    };
    value
}

abi Observations {
    event Value(value: i64);
}

test "Annotated Boolean tuple let-else" {
    emit Value(select((42, true)));
    emit Value(select((91, false)));
}
