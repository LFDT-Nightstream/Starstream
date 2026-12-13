enum Choice { Pick { value: i64 }, Missing } fn f(c: Choice) -> i64 { let mut Choice::Pick { value } = c else { return 0; }; value = value + 1; value }
