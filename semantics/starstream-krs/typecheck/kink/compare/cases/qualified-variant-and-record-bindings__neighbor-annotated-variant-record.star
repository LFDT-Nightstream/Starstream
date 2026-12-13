enum Choice { Pick { value: i64 }, Missing } fn f(c: Choice) -> i64 { let Choice::Pick { value }: Choice = c else { return 0; }; value }
