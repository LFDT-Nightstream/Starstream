struct Inner { value: i64 }
struct Other { value: i64 }

fn identity(input: Result<(Option<bool>, bool), Inner>) -> Result<(Option<bool>, bool), Inner> {
    input
}

fn choose(input: Result<(Option<bool>, bool), Inner>) -> i64 {
    match identity(input) {
        Result::Ok((Option::Some(_), _)) => { 1 },
        Result::Ok((Option::None, _)) => { 2 },
        Result::Err(Other { value }) => { value },
    }
}
