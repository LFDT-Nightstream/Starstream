fn unwrap_or_return(result: Result<i64, i64>) -> i64 {
    let Result::Ok(value) = result else {
        while (false) {}
        return 0;
    };
    value
}
