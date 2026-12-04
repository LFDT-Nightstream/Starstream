abi Observations { event Value(value: i64); }

fn choose() -> i64 {
    let Option::Some((42, true)) = Option::None else {
        return -19;
    };
    42
}

test "Observe" {
    emit Value(choose());
}
