enum Flag { On, Off }
struct Inner { value: i64 }

fn partition(input: Result<Flag, Inner>) -> i64 {
    match input {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Flag::On) => { 1 },
        Result::Ok(Flag::Off) => { 2 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(partition(Result::Ok(Flag::On)));
    emit Value(partition(Result::Ok(Flag::Off)));
    emit Value(partition(Result::Err(Inner { value: 41 })));
}
