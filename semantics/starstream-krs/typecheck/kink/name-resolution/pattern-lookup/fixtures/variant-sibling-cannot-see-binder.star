enum Choice { Value(i64), Empty }
fn project(input: Choice) -> i64 { match input { Choice::Value(x) => { x }, Choice::Empty => { x }, } }
