struct Point { value: i64 }
fn probe() -> i64 {
    (Point { value: 1 })(missing)
}