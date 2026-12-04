fn select(pair: (i64, bool)) -> i64 {
    let mut (value, true) = pair else {
        return -23;
    };
    value = value + 5;
    value
}

abi Observations {
    event Value(value: i64);
}

test "Mutable Boolean tuple let-else" {
    emit Value(select((37, true)));
    emit Value(select((92, false)));
}
