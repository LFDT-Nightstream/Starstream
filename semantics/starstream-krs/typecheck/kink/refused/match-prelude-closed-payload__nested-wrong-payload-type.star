fn select(input: Result<Option<i64>, i64>) -> i64 {
    let Result::Ok(Option::Some(true)) = input else { return -1; };
    1
}
