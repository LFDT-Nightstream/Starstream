struct Inner { value: i64 }

fn partition(input: Option<Result<bool, Inner>>) -> i64 {
    match input {
        Option::Some(Result::Err(Inner { value })) => { value },
        Option::Some(Result::Ok(false, true)) => { 1 },
        Option::Some(Result::Ok(true)) => { 2 },
        Option::None => { 3 },
    }
}
