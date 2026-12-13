enum Choice { Pick(i64), Missing }
fn f(choice: Choice) -> i64 { let x = 8; let Choice::Missing = choice else { return 0; }; let x = 1; x }
