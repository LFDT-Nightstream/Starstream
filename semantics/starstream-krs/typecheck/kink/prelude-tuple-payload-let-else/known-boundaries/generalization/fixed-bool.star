abi Observations { event Value(value: i64); }

fn choose() -> i64 {
    let Option::Some((value, true)): Option<(bool, bool)> = Option::None else {
        return -19;
    };
    let flag: bool = value;
    value
}

test "Observe" {
    emit Value(choose());
}
