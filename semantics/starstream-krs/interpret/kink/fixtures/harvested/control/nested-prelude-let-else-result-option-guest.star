fn select(input: Result<Option<i64>, i64>) -> i64 {
    let Result::Ok(Option::Some(value)) = input else { return -1; };
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(select(Result::Ok(Option::Some(42))));
    emit Value(select(Result::Ok(Option::None)));
    emit Value(select(Result::Err(7)));
}
