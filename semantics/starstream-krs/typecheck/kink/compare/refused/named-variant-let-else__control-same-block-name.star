fn f(result: Result<i64, i64>) -> i64 { let value = 3; let Result::Ok(value) = result else { return value; }; value }
