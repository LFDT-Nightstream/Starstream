struct Inner { value: i64 }

fn inspect(input: Result<(Inner, bool), Inner>) -> i64 {
    let alias = input;
    match alias {
        Result::Err(Inner { value }) => { value },
        Result::Ok((Inner { value }, _)) => { value },
    }
}
