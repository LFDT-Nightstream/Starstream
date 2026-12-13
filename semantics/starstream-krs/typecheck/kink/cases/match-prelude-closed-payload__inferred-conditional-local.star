struct Inner { value: i64 }

fn partition(pick: bool) -> i64 {
    let input = if (pick) { Result::Ok((true, false)) } else { Result::Err(Inner { value: 7 }) };
    match input {
        Result::Ok((true, _)) => { 1 },
        Result::Ok((false, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
