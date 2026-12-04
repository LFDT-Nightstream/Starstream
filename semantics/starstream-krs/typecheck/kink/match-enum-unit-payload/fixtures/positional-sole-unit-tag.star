enum Choice { Value(()) }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(()) => { 1 },
    }
}
