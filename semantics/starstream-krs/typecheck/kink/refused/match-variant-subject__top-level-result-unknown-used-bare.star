fn choose(choice: Result<bool, i64>) -> i64 {
    match choice {
        Result::Unknown => { 1 },
        _ => { 2 },
    }
}
