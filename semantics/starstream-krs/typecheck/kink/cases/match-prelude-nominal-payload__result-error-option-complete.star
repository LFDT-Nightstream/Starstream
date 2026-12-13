fn choose(input: Result<i64, (Option<bool>, bool)>) -> i64 {
    match input {
        Result::Err((Option::Some(_), _)) => { 1 },
        Result::Err((Option::None, _)) => { 2 },
        Result::Ok(value) => { value },
    }
}
