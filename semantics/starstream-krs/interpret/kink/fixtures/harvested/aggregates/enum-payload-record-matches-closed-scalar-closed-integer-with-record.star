struct Inner { value: i64 }

fn partition(input: Result<i64, Inner>) -> i64 {
    match input {
        Result::Err(Inner { value }) => { value },
        Result::Ok(5) => { 1 },
        _ => { 2 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition(Result::Ok(5)));
    emit Value(partition(Result::Ok(6)));
    emit Value(partition(Result::Err(Inner { value: 43 })));
}
