struct Point { value: i64 }
fn f(point: Point) -> i64 { let Point { value: a, value: b } = point; a }
