enum Choice { Value { pair: (bool, bool) }, Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value { pair: (true, true) } => { 1 },
        Choice::Value { pair: (false, false) } => { 2 },
        Choice::Missing => { 3 },
    }
}
