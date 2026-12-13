enum Choice { Missing, Pick(i64) } fn f(choice: Choice, prior: i64) -> i64 { let local = prior; let Choice::Missing = choice else { return 0; }; let local = 1; local }
