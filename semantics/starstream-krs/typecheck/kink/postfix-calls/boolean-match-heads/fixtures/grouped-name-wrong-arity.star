fn inc(value: i64) -> i64 { value + 1 }
fn probe() -> i64 {
    ((inc))(outside, 1)
}