abi Observations { event Value(value: i64); }

fn choose() -> i64 {
    let Option::Some((_, _)) = Option::None else {
        return -19;
    };
    42
}

test "Observe" {
    emit Value(choose());
}
