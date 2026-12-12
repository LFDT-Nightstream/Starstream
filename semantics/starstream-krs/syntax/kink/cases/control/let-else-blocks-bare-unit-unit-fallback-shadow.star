enum Choice { Pick(i64), Missing }
fn f(choice: Choice) -> i64 { let x = 8; let Choice::Missing = choice else { let x = 0; return x; }; x }
