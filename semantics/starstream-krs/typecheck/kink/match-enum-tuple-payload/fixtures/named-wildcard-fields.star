enum Choice { Value { pair: (bool, bool) }, Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { pair: (left, right) } => { 1 },
        Choice::Missing => { 3 },
    }
}
