enum Choice { Pick(i64), Missing } fn f(c: Choice) -> i64 { let pub Choice::Missing = c else { return 0; }; 1 }
