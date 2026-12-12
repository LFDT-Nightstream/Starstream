fn choose(input: Option<i64>) -> i64 {
    match input {
        Option::Absent(value) => { value },
        _ => { 0 },
    }
}
