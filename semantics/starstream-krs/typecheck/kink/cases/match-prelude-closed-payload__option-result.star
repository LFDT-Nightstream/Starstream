fn select(input: Option<Result<i64, bool>>) -> i64 {
    let Option::Some(Result::Ok(value)) = input else { return -1; };
    value
}
