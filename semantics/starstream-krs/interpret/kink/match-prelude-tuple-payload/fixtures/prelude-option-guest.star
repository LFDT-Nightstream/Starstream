abi Observations { event Value(value: i64); }

fn optional(choice: Option<(bool, i64)>) -> i64 {
    match choice {
        Option::Some((true, n)) => { n },
        Option::Some((false, n)) => { n + 1 },
        Option::None => { 9 },
    }
}

fn inferred() -> i64 {
    match Option::Some((true, 51)) {
        Option::Some((true, n)) => { n },
        Option::Some((false, n)) => { n + 1 },
        Option::None => { 13 },
    }
}

test "Observe" {
    emit Value(optional(Option::Some((true, 21))));
    emit Value(optional(Option::Some((false, 21))));
    emit Value(optional(Option::None));
    emit Value(inferred());
}
