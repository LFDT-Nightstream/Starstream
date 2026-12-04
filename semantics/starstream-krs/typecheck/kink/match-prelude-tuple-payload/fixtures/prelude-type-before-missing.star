abi Observations { event Value(value: i64); }

fn either(choice: Result<(bool, i64), (i64, bool)>) -> i64 {
    match choice {
        Result::Ok((true, n)) => { n },
        Result::Ok((false, n)) => { n + 2 },
        Result::Err((true, true)) => { 4 },
    }
}
