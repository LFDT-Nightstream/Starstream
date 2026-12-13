enum Choice { Value { pair: (bool, bool) }, Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { pair: (_, _) } => { 1 },
        Choice::Value { pair: (42, _) } => { 2 },
        Choice::Missing => { 3 },
    }
}
