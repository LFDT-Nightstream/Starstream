enum Choice { Pick(i64), Missing } fn f(c: Choice) { let mut Choice::Missing: Choice = c else { return; }; }
