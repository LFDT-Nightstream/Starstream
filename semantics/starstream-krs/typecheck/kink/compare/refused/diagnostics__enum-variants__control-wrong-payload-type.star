enum Choice { Unit, Count(i64), Named { count: i64 }, Empty() }
fn check() { Choice::Count(true); }
