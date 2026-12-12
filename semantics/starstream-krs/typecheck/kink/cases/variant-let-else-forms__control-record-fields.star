enum Choice { Pick { value: i64 }, Missing } fn f(choice: Choice) -> i64 { let Choice::Pick { value } = choice else { return 0; }; value }
