struct Inner { value: i64 }
struct Twin { value: i64 }

fn inspect(pick: bool, left: Result<(Inner, bool), Inner>, right: Result<(Twin, bool), Inner>) -> i64 {
    match (if (pick) { left } else { right }) {
        Result::Err(Inner { value }) => { value },
        Result::Ok((Inner { value }, _)) => { value },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(inspect(true, Result::Ok((Inner { value: 41 }, true)), Result::Ok((Twin { value: 58 }, false))));
    emit Value(inspect(false, Result::Ok((Inner { value: 41 }, true)), Result::Ok((Twin { value: 58 }, false))));
    emit Value(inspect(false, Result::Ok((Inner { value: 0 }, true)), Result::Err(Inner { value: 17 })));
}
