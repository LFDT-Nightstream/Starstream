fn f(result: Result<i64, i64>) -> i64 { let Result::Ok(value) = result else { return 0; }; let value = 3; value }
