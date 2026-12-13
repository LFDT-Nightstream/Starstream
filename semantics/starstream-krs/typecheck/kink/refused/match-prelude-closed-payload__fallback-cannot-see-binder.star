fn select(input: Result<Option<i64>, i64>) -> i64 {
    let Result::Ok(Option::Some(value)) = input else { return value; };
    value
}
