enum Choice { Empty, Present {} }
fn pick(value: Choice) -> i64 { match value { Choice::Empty => { 0 }, Choice::Present {} => { 1 }, } }
