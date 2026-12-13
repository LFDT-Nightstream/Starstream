fn f(result: Result<i64, i64>) -> i64 { let Result::Ok(one, two) = result else { return 0; }; one }
