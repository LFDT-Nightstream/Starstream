enum Choice { Value(bool), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(_) => { 1 },
        Choice::Value(true) => { 2 },
        Choice::Empty => { 3 },
    }
}
