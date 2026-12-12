fn f(result: Result<i64, i64>) -> i64 { let Result::Missing(value) = result else { return missing; }; value }
