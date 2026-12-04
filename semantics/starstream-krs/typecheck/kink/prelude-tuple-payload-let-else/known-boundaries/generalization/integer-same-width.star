abi Observations { event Value(value: i8); }

fn choose() -> i8 {
    let Option::Some((value, true)) = Option::Some((1, true)) else {
        return -19;
    };
    let flag: i8 = value;
    value
}

test "Observe" {
    emit Value(choose());
}
