enum Choice { Value { data: u8 }, Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { data: 0x2a } => { 1 },
        Choice::Value { data: 42 } => { 2 },
        _ => { 3 },
    }
}
