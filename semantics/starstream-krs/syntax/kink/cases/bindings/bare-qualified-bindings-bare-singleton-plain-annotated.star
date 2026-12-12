enum Only { Missing } fn f(c: Only) -> i64 { let Only::Missing: Only = c; 3 }
