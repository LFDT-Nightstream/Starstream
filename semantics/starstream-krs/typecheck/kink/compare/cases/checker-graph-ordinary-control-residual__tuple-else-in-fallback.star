fn unwrap_or_return(result: Result<i64, i64>, pair: (bool, i64)) -> i64 {
    let Result::Ok(value) = result else {
        let (true, fallback) = pair else {
            return 0;
        };
        return fallback;
    };
    value
}
