struct Inner { value: i64 }

fn partition() -> i64 {
    match Result::Ok((true, false)) {
        Result::Ok((true, _)) => { 1 },
        Result::Ok((false, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
