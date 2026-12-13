fn choose(input: Option<i64>) -> i64 {
    match input {
        Option::None(value) => { value },
        _ => { 0 },
    }
}
