abi Observations { event Value(value: i64); }

fn optional(choice: Option<(bool, i64)>) -> i64 {
    match choice {
        Option::Some((true, n), _) => { n },
        Option::Some((false, n)) => { n + 1 },
        Option::None => { 9 },
    }
}

fn either(choice: Result<(bool, i64), bool>) -> i64 {
    match choice {
        Result::Ok((true, n)) => { n },
        Result::Ok((false, n)) => { n + 2 },
        Result::Err(_) => { 11 },
    }
}

test "Observe" {
    emit Value(optional(Option::Some((true, 21))));
    emit Value(optional(Option::Some((false, 21))));
    emit Value(optional(Option::None));
    emit Value(either(Result::Ok((true, 31))));
    emit Value(either(Result::Ok((false, 31))));
    emit Value(either(Result::Err(false)));
}
