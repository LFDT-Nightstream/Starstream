abi Observations { event Value(value: i64); }

fn either(choice: Result<(bool, i64), (i64, bool)>) -> i64 {
    match choice {
        Result::Ok((true, n)) => { n },
        Result::Ok((false, n)) => { n + 2 },
        Result::Err((n, true)) => { n + 3 },
        Result::Err((n, false)) => { n + 4 },
    }
}

test "Observe" {
    emit Value(either(Result::Ok((true, 31))));
    emit Value(either(Result::Ok((false, 31))));
    emit Value(either(Result::Err((41, true))));
    emit Value(either(Result::Err((41, false))));
}
