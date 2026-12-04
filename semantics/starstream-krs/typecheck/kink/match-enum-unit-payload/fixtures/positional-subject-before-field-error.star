enum Choice { Value(bool), Empty }
fn choose(choice: i64) -> i64 {
    match choice {
        Choice::Value(()) => { 1 },
        Choice::Empty => { 2 },
    }
}
