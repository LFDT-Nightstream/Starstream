fn unwrap(value: Result<i64, i64>) -> i64 { let Result::Missing(out) = value; out }
