fn choose(input: Option<(Option<bool>, bool)>) -> i64 {
    match input {
        Option::Some((Option::Some(_), _)) => { 1 },
        Option::Some((Option::None, _)) => { 2 },
        Option::None => { 3 },
    }
}
