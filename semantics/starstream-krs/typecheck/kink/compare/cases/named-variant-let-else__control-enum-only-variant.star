enum Choice { Pick(i64) } fn f(choice: Choice) -> i64 { let Choice::Pick(value) = choice else { return 0; }; value }
