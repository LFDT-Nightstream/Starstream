enum Choice { Value { data: bool, later: bool }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: 0, unknown: _ } => { 1 },
        Choice::Empty => { 2 },
    }
}
