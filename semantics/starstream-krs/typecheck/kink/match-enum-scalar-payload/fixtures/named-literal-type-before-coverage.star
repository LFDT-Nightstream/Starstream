enum Choice { Value { data: bool }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: 42 } => { 1 },
        Choice::Empty => { 2 },
    }
}
