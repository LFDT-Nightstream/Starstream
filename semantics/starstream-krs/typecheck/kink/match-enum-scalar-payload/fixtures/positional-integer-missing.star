enum Choice { Value(u8), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(42) => { 1 },
        Choice::Value(43) => { 2 },
        Choice::Empty => { 3 },
    }
}
