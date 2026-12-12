fn choose(choice: Option<i64>) -> i64 {
    match choice {
        Option::Some => { 1 },
        _ => { 2 },
    }
}
