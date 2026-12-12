script fn seed() -> i64 {
    39
}

fn f() -> i64 {
    take(seed())
}

fn take(value: i64) -> i64 {
    value
}
