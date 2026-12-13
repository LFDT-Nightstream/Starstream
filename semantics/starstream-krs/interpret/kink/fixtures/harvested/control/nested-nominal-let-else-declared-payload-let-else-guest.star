enum Flag { On(i64), Off }

fn select(input: Result<Flag, i64>) -> i64 {
    let Result::Ok(Flag::On(value)) = input else { return -1; };
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(select(Result::Ok(Flag::On(42))));
    emit Value(select(Result::Ok(Flag::Off)));
    emit Value(select(Result::Err(7)));
}
