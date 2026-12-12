fn test(r: Result<i64, i64>) -> i64 {
    match r {
        Result::Ok(value) => {
            value
        },
        Result::Err(code) => {
            0 - code
        },
    }
}
