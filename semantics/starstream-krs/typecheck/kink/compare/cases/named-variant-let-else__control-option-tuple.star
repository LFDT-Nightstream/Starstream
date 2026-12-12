fn f(option: Option<i64>) -> i64 { let Option::Some(value) = option else { return 0; }; value }
