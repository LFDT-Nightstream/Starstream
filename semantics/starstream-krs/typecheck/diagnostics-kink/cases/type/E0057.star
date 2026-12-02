fn unwrap(result: Result<i64, i64>) -> i64 {
    let Result::Ok(value) = result;
    value
}
