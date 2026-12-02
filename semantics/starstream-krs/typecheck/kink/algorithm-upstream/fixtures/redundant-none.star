
script fn run(value: Option<i64>) -> i64 {
    match value {
        _ => { 0 },
        Option::None => { 1 },
    }
}
