struct Inner { value: i64 }

fn partition(input: Result<bool, Inner>) -> i64 {
    match input {
        Result::Err(Inner { value }) => { value },
        Result::Ok(false) => { 1 },
        _ => { 2 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition(Result::Ok(false)));
    emit Value(partition(Result::Ok(true)));
    emit Value(partition(Result::Err(Inner { value: 37 })));
}
