struct Inner { value: i64 }

fn identity(input: Result<(Option<bool>, bool), Inner>) -> Result<(Option<bool>, bool), Inner> {
    input
}

fn choose(input: Result<(Option<bool>, bool), Inner>) -> i64 {
    match identity(input) {
        Result::Ok((Option::Some(_), _)) => { 1 },
        Result::Ok((Option::None, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}

abi Observations { event Value(value: i64); }
test "Observe" {
    emit Value(choose(Result::Ok((Option::Some(true), false))));
    emit Value(choose(Result::Ok((Option::None, true))));
    emit Value(choose(Result::Err(Inner { value: 37 })));
}
