enum Choice { Value(()), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(_) => { 1 },
        Choice::Value(()) => { 2 },
        Choice::Empty => { 3 },
    }
}
