struct Inner { value: i64 }

fn partition(input: Result<bool, Inner>) -> i64 {
    match input {
        Result::Err(Inner { value }) => { value },
        Result::Ok(false) => { 1 },
        _ => { 2 },
    }
}
