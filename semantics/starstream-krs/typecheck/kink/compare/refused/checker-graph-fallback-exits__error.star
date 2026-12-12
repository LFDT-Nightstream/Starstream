fn unwrap_or_trap(result: Result<i64, i64>) -> i64 {
    let Result::Ok(value) = result else {
        error;
    };
    value
}
