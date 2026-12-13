fn unwrap_or_return(result: Result<i64, i64>, pair: ((), i64)) -> i64 {
    let Result::Ok(value) = result else {
        let ((), fallback,) = pair;
        return fallback;
    };
    value
}
