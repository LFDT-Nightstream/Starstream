enum Inner { Value(i64) } enum Choice { Pick(Inner), Missing } fn f(choice: Choice) -> i64 { let Choice::Pick(Inner::Value(value)) = choice else { return 0; }; value }
