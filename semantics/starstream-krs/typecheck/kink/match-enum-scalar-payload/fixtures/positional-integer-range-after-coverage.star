enum Choice { Value(u8), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(0x100) => { 1 },
        Choice::Empty => { 2 },
    }
}
