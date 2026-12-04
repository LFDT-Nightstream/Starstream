abi Observations { event Value(value: i64); }

fn optional(choice: i64) -> i64 {
    match choice {
        Option::Some((true, n)) => { n },
        Option::Some((false, n)) => { n + 1 },
        Option::None => { 9 },
    }
}
