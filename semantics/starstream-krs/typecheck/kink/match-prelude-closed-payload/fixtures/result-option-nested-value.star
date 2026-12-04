struct Inner { value: i64 }

fn choose(input: Result<(Option<bool>, bool), Inner>) -> i64 {
    match input {
        Result::Ok((Option::Some(value), _)) => { if (value) { 1 } else { 3 } },
        Result::Ok((Option::None, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
