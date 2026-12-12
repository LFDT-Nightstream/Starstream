struct Inner { value: i64 }

fn partition(input: Option<Result<bool, Inner>>) -> i64 {
    match input {
        Option::Some(Result::Err(Inner { value })) => { value },
        Option::Some(Result::Ok(false)) => { 1 },
        Option::Some(Result::Ok(true)) => { 2 },
        Option::None => { 3 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition(Option::Some(Result::Ok(false))));
    emit Value(partition(Option::Some(Result::Ok(true))));
    emit Value(partition(Option::Some(Result::Err(Inner { value: 51 }))));
    emit Value(partition(Option::None));
}
