enum Choice { Value { data: i64, later: bool }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: (), unknown: _ } => { 1 },
        Choice::Empty => { 2 },
    }
}
