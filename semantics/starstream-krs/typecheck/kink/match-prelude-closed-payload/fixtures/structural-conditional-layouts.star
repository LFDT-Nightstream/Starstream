struct Inner { value: i64 }
struct Twin { value: i64 }

fn inspect(pick: bool, left: Result<(Inner, bool), Inner>, right: Result<(Twin, bool), Inner>) -> i64 {
    match (if (pick) { left } else { right }) {
        Result::Err(Inner { value }) => { value },
        Result::Ok((Inner { value }, _)) => { value },
    }
}
