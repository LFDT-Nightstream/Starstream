enum Only { Pick(i64) } fn f(c: Only) { let Only::Pick = c; }
