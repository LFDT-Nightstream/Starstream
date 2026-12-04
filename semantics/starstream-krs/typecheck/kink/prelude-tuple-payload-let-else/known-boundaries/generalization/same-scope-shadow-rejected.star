abi Observations { event Value(value: i64); }

fn choose() -> i64 {
    let Option::Some((value, true)) = Option::None else {
        return -19;
    };
    let value: i64 = 11;
    let flag: bool = value;
    value
}

test "Observe" {
    emit Value(choose());
}
