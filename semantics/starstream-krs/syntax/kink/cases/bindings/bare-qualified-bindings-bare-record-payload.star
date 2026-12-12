enum Only { Pick { value: i64 } } fn f(c: Only) { let Only::Pick = c; }
