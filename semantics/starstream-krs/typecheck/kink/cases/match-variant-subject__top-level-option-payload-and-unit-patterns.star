fn choose(choice: Option<i64>) -> i64 {
    match choice {
        Option::Some(value) => { value },
        Option::None => { 0 },
    }
}
