enum Choice { Pick(i64), Missing } fn f(c: Choice) { let Choice::Missing: Choice = c else { return; }; }
