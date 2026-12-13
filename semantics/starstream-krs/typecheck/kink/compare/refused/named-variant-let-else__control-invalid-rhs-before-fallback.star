fn f(result: Result<i64, i64>) -> i64 { let Result::Ok(value) = missing else { let x = 0; }; value }
