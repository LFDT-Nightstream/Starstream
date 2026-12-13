struct Inner { value: i64 }

fn choose(input: Result<(Option<bool>, bool), Inner>) -> i64 {
    match input {
        Option::Some((Option::Some(_), _)) => { 1 },
        Result::Ok((Option::None, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
