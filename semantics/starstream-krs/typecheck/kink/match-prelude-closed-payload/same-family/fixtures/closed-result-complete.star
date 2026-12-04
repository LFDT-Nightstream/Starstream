struct Inner { value: i64 }

fn choose(input: Result<(Result<bool, i64>, bool), Inner>) -> i64 {
    match input {
        Result::Ok((Result::Ok(_), _)) => { 1 },
        Result::Ok((Result::Err(value), _)) => { value },
        Result::Err(Inner { value }) => { value },
    }
}
