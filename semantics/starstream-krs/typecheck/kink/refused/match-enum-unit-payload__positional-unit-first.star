enum Choice { Value(()), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(()) => { 1 },
        Choice::Value(_) => { 2 },
        Choice::Empty => { 3 },
    }
}
