struct Inner { value: i64 }

fn partition() -> i64 {
    match Result::Err(Inner { value: 51 }) {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some(false)) => { 1 },
        Result::Ok(Option::Some(true)) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition());
}
