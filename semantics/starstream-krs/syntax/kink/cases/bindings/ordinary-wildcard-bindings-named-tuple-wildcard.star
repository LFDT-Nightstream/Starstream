enum Only { Item(i64, bool) } fn f(c: Only) -> i64 { let Only::Item(value, _) = c; value }
