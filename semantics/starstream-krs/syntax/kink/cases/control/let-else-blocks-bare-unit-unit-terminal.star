enum Choice { Pick(i64), Missing }
fn f(choice: Choice) { let Choice::Missing = choice else { return; }; }
