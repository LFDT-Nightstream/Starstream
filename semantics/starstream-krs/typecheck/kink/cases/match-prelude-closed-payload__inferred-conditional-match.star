struct Inner { value: i64 }

fn partition(pick: bool) -> i64 {
    match (if (pick) { Result::Ok((true, false)) } else { Result::Err(Inner { value: 7 }) }) {
        Result::Ok((true, _)) => { 1 },
        Result::Ok((false, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
