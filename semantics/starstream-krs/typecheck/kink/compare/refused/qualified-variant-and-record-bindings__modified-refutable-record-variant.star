enum Choice { Pick { value: i64 }, Missing } fn f(c: Choice) -> i64 { let mut Choice::Pick { value } = c; value = value + 1; value }
