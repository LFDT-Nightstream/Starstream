enum Choice { Missing, Pick(i64) } fn f(choice: Choice) -> i64 { let Choice::Missing = choice else { return unknown; }; 5 }
