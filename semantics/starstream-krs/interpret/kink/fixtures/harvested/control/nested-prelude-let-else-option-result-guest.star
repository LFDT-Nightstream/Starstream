fn select(input: Option<Result<i64, bool>>) -> i64 {
    let Option::Some(Result::Ok(value)) = input else { return -1; };
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(select(Option::Some(Result::Ok(43))));
    emit Value(select(Option::Some(Result::Err(true))));
    emit Value(select(Option::None));
}
