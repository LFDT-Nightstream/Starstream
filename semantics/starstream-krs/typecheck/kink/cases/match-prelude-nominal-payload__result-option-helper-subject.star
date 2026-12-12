fn identity(input: Result<(Option<bool>, bool), i64>) -> Result<(Option<bool>, bool), i64> {
    input
}

fn choose(input: Result<(Option<bool>, bool), i64>) -> i64 {
    match identity(input) {
        Result::Ok((Option::Some(_), _)) => { 1 },
        Result::Ok((Option::None, _)) => { 2 },
        Result::Err(value) => { value },
    }
}
