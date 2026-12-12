enum Choice { Pick(i64), Missing }
fn f() -> i64 { let Choice::Missing = 3 else { return 0; }; 1 }
