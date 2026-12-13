enum Choice { Value { data: i64, enabled: bool }, Empty }
fn choose(choice: i64) -> i64 {
    match choice {
        Choice::Absent { data } => { 1 },
        _ => { 2 },
    }
}
