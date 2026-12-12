enum Choice { Pick(i64), Missing } fn f(c: i64) { let Choice::Missing = c; }
