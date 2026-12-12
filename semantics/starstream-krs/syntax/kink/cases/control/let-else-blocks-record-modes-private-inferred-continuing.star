struct Point { value: i64 } fn f(p: Point) -> i64 { let Point { value } = p else { return 0; }; value }
