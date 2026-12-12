fn choose(choice: Option<(bool, i64)>) -> i64 {
    match choice {
        Option::Some((_, n)) => { n },
        Option::Some((true, false)) => { 9 },
        Option::None => { 3 },
    }
}
