fn f(result: i64) -> i64 { let Result::Ok(value) = result else { return 0; }; value }
