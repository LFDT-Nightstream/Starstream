enum Choice { Value(bool), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(true) => { 1 },
        Choice::Empty => { 2 },
    }
}
