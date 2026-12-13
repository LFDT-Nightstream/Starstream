enum Choice { Value((u8, bool)), Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value((0x2a, _)) => { 1 },
        Choice::Value((42, _)) => { 2 },
        _ => { 3 },
    }
}
