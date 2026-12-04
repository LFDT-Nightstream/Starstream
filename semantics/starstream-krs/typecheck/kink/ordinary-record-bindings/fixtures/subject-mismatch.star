struct Point { value: i64 }
fn f(point: bool) -> i64 { let Point { value } = point; value }
