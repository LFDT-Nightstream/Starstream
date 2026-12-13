struct Point { value: i64 } fn f(p: Point) { let Point { value } = p else { return; }; }
