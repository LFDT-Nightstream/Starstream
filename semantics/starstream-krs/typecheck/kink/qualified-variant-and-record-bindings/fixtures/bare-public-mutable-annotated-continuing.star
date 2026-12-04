enum Choice { Pick(i64), Missing } fn f(pub c: Choice) -> i64 { let pub mut Choice::Missing: Choice = c else { return 0; }; 1 }
