fn choose(input: Option<(Result<bool, i64>, bool)>) -> i64 {
    match input {
        Option::Some((Result::Ok(_), _)) => { 1 },
        Option::Some((Result::Err(value), _)) => { value },
        Option::None => { 3 },
    }
}
