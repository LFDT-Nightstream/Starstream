enum Choice { Empty, Present(i64) }
fn pick(value: Choice) -> i64 { match value { Choice::Empty => { 0 }, Choice::Present(amount) => { let amount = 8; amount }, } }
