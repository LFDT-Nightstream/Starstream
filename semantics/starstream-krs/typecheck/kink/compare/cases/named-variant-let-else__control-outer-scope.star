fn f(result: Result<i64, i64>, value: i64) -> i64 { let Result::Ok(value) = result else { return value; }; value }
