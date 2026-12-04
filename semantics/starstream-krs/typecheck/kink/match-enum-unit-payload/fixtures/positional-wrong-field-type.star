enum Choice { Value(i64), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(()) => { 1 },
        Choice::Empty => { 2 },
    }
}
