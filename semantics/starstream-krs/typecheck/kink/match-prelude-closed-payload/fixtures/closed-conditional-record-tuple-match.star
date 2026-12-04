struct Inner { value: i64 }

fn partition(pick: bool, left: Result<(Inner, bool), Inner>, right: Result<(Inner, bool), Inner>) -> i64 {
    match (if (pick) { left } else { right }) {
        Result::Err(Inner { value }) => { value },
        Result::Ok((Inner { value }, _)) => { value },
    }
}
