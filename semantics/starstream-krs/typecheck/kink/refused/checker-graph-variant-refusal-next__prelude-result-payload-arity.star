fn choose(input: Result<i64, bool>) -> i64 {
    match input {
        Result::Ok(value, _) => { value },
        _ => { 0 },
    }
}
