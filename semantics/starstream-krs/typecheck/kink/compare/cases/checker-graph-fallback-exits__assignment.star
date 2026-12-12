fn unwrap_or_return(result: Result<i64, i64>) -> i64 {
    let mut fallback = 1;
    let Result::Ok(value) = result else {
        fallback = 3;
        return fallback;
    };
    value
}
