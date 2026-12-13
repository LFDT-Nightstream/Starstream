fn f(result: Result<i64, bool>) -> i64 { let Result::Ok(_) = result else { return 0; }; 1 }
