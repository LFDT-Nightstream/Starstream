enum Choice { Value { data: i64 }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: () } => { 1 },
        Choice::Empty => { 2 },
    }
}
