struct Point { value: i64 } fn f(p: Point) { let Point { value }: Point = p else { return; }; }
