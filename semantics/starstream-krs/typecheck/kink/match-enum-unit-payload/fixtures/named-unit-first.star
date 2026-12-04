enum Choice { Value { data: () }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: () } => { 1 },
        Choice::Value { data: _ } => { 2 },
        Choice::Empty => { 3 },
    }
}
