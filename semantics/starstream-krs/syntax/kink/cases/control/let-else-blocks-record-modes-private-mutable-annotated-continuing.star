struct Point { value: i64 } fn f(p: Point) -> i64 { let mut Point { value }: Point = p else { return 0; }; value = value + 1; value }
