fn select(input: Result<Option<i64>, i64>) -> i64 {
    let Result::Ok(Option::Some(value)): Result<Option<i64>, i64> = input else { return -1; };
    value
}
