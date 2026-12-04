enum Choice { Value(i64, bool), Empty }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value(data, _) => { 1 },
        _ => { 2 },
    }
}
