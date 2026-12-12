fn select(value: i64, enabled: bool) -> i64 {
    if (enabled) { value } else { 0 }
}

fn probe() -> i64 {
    ((select))(false, missing)
}
