enum Choice { Pick(i64), Missing } fn f(pub c: Choice) { let pub Choice::Missing: Choice = c else { return; }; }
