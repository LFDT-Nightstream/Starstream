struct Point { inner: Value } struct Value { data: i64 } fn f(p: Point) { let mut Point { inner: Value { data } } = p else { return; }; }
