abi Observations { event Value(value: i64); }

fn choose() -> i64 {
    let Option::Some((value, true)) = Option::Some((1, true)) else {
        return -19;
    };
    let flag: i8 = value;
    value
}

test "Observe" {
    emit Value(choose());
}
