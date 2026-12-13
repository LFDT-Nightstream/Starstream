struct Point { value: i64 } fn f(p: Point) -> i64 { let mut Point { value }: Point = p; value = value + 1; value }
