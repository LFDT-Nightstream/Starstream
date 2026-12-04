abi Observations { event Value(value: i64); }

fn choose() -> i64 {
    let Option::Some((value, true)) = Option::None else {
        return -19;
    };
    value
}

test "Observe" {
    emit Value(choose());
}
