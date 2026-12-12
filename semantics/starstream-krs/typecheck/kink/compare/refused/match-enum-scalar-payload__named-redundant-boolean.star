enum Choice { Value { data: bool }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: true } => { 1 },
        Choice::Value { data: false } => { 2 },
        Choice::Value { data: true } => { 3 },
        Choice::Empty => { 4 },
    }
}
