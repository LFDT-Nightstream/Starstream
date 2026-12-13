abi Observations { event Value(value: i64); }

fn choose() -> i64 {
    let mut Option::Some((value, true)) = Option::None else {
        return -19;
    };
    value = 7;
    let flag: bool = value;
    value
}

test "Observe" {
    emit Value(choose());
}
