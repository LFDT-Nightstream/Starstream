struct Inner { value: i64 }

fn produce() -> Result<(Option<bool>, bool), Inner> {
    Result::Err(Inner { value: 37 })
}

fn choose() -> i64 {
    match produce() {
        Result::Ok((Option::Some(_), _)) => { 1 },
        Result::Ok((Option::None, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
