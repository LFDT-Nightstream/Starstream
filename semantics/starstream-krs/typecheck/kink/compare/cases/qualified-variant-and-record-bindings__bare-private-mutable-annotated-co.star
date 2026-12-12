enum Choice { Pick(i64), Missing } fn f(c: Choice) -> i64 { let mut Choice::Missing: Choice = c else { return 0; }; 1 }
