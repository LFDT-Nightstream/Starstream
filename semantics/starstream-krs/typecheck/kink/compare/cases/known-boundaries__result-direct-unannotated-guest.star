abi Observations { event Value(value: i64); }

fn choose() -> i64 {
    let Result::Err((value, true)) = Result::Err((44, true)) else {
        return -19;
    };
    value
}

test "Observe" {
    emit Value(choose());
}
