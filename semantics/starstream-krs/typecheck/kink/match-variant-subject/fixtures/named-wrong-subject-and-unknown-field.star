enum Choice { Value { data: i64, enabled: bool }, Empty }
fn choose(choice: i64) -> i64 {
    match choice {
        Choice::Value { data, absent: _ } => { 1 },
        _ => { 2 },
    }
}
