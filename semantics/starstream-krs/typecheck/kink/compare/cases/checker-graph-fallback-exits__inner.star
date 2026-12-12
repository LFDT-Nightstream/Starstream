fn unwrap_or_return(result: Result<i64, i64>, second: Result<i64, i64>) -> i64 {
    let Result::Ok(value) = result else {
        let Result::Ok(other) = second else { return 0; };
        return other;
    };
    value
}
