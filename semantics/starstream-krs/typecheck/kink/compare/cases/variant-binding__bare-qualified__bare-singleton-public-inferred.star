enum Only { Missing } fn f(pub c: Only) -> i64 { let pub Only::Missing = c; 3 }
