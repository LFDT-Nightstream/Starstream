fn f(pair: ((i64, bool), i64)) -> i64 { let ((value, _), other) = pair else { return 0; }; value + other }
