enum Flag { On, Off }
struct Inner { value: i64 }

fn partition() -> i64 {
    match Result::Err(Inner { value: 41 }) {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Flag::On) => { 1 },
        Result::Ok(Flag::Off) => { 2 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition());
}
