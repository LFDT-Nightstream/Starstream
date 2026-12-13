fn choose(choice: Result<bool, i64>) -> i64 {
    match choice {
        Result::Err => { 1 },
        _ => { 2 },
    }
}
