struct Point { value: i64 }
fn probe() -> i64 {
    let point = Point { value: 3 };
    ((point.unknown))(missing)
}