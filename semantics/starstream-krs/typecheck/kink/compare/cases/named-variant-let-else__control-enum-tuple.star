enum Choice { Pick(i64, bool), Nothing } fn f(choice: Choice) -> i64 { let Choice::Pick(value, _) = choice else { return 0; }; value }
