enum Choice { Value { data: () }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: () } => { 1 },
    }
}
