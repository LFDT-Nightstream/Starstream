fn choose(a: bool, b: bool) -> u8 {
    let value: u8 = if (a) {
        1
    } else if (b) {
        2
    } else {
        3
    };
    value
}

abi Observations {
    event Value(value: i64);
}

fn observe_value(value: u8) -> i64 {
    match value {
        1 => { 1 },
        2 => { 2 },
        3 => { 3 },
        _ => { 0 },
    }
}

test "Observe" {
    emit Value(observe_value(choose(true, true)));
    emit Value(observe_value(choose(false, true)));
    emit Value(observe_value(choose(false, false)));
}
