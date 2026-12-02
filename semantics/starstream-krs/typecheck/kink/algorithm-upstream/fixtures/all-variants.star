
script fn run(value: Option<i64>) -> i64 {
    match value {
        Option::None => { 0 },
        Option::Some(_) => { 1 },
    }
}
