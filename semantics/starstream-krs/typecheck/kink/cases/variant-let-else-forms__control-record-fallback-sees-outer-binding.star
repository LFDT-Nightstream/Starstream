enum Choice { Pick { value: i64 }, Missing } fn f(choice: Choice, value: i64) -> i64 { let Choice::Pick { value } = choice else { return value; }; value }
