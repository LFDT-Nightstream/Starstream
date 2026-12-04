struct Point { x: i64, y: bool }
fn f(point: Point) -> i64 { let Point { y: _, x: chosen } = point; chosen }
