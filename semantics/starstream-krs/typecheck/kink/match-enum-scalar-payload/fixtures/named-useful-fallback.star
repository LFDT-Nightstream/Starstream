enum Choice { Value { data: bool }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: true } => { 1 },
        Choice::Value { data: _ } => { 2 },
        Choice::Empty => { 3 },
    }
}
