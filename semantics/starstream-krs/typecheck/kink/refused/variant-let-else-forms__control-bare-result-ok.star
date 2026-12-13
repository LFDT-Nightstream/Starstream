fn f(choice: Result<i64, i64>) -> i64 { let Result::Ok = choice else { return 0; }; 1 }
