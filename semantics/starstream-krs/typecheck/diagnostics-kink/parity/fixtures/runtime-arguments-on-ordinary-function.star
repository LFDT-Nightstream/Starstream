fn identity(value: i64) -> i64 {
    value
}

script fn run() -> i64 {
    runtime identity(7)
}
