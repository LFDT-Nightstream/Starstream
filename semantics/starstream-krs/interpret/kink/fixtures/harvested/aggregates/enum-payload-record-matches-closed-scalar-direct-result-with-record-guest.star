struct Inner { value: i64 }

fn partition() -> i64 {
    match Option::Some(Result::Err(Inner { value: 51 })) {
        Option::Some(Result::Err(Inner { value })) => { value },
        Option::Some(Result::Ok(false)) => { 1 },
        Option::Some(Result::Ok(true)) => { 2 },
        Option::None => { 3 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition());
}
