struct Point { value: i64 } fn f(pub p: Point) -> i64 { let pub mut Point { value } = p else { return 0; }; value = value + 1; value }
