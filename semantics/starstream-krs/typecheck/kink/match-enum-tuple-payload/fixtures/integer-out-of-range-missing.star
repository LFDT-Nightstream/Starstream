enum Choice { Value((u8, bool)), Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value((0x100, _)) => { 1 },
        Choice::Missing => { 3 },
    }
}
