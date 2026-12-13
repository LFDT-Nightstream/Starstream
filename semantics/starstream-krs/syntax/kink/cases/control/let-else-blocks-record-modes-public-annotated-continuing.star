struct Point { value: i64 } fn f(pub p: Point) -> i64 { let pub Point { value }: Point = p else { return 0; }; value }
