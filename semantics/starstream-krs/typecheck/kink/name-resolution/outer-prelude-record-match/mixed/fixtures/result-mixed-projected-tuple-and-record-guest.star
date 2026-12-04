struct Leaf { value: i64 }
fn choose(input: Result<(i64, bool), Leaf>) -> i64 {
    match input {
        Result::Ok((7, true)) => { 17 },
        Result::Ok(_) => { -2 },
        Result::Err(Leaf { value }) => { value },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Result::Ok((7, true))));
    emit Value(choose(Result::Ok((7, false))));
    emit Value(choose(Result::Err(Leaf { value: 41 })));
}
