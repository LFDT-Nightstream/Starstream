struct Inner { value: i64 }

fn partition() -> i64 {
    match Result::Err(Inner { value: 37 }) {
        Result::Err(Inner { value }) => { value },
        Result::Ok(false) => { 1 },
        _ => { 2 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition());
}
