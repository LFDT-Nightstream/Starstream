enum Only { Pick { value: i64 } } fn f(c: Only) -> i64 { let mut Only::Pick { value } = c; value = value + 1; value }
