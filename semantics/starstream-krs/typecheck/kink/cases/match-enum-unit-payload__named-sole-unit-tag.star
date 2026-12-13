enum Choice { Value { data: () } }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: () } => { 1 },
    }
}
