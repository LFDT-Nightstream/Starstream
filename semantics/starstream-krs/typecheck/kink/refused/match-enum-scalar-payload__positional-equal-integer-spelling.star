enum Choice { Value(u8), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(0x2a) => { 1 },
        Choice::Value(42) => { 2 },
        _ => { 3 },
    }
}
