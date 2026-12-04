enum Choice { Value((u8, bool)), Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value((0x2a, _)) => { 1 },
        Choice::Value((_, _)) => { 2 },
        Choice::Missing => { 3 },
    }
}
