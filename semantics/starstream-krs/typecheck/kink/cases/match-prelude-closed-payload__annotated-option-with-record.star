struct Inner { value: i64 }

fn partition(input: Result<Option<bool>, Inner>) -> i64 {
    match input {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some(false)) => { 1 },
        Result::Ok(Option::Some(true)) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}
