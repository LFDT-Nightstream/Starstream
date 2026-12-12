fn f(result: Result<bool, i64>) -> i64 { let Result::Err(value) = result else { return 0; }; value }
