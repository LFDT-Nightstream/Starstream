enum Choice { Value { data: u8 }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: 0x100 } => { 1 },
        _ => { 2 },
    }
}
