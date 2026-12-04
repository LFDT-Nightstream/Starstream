enum Choice { Value(i64, bool), Empty }
fn choose(choice: i64) -> i64 {
    match choice {
        Choice::Empty => { 1 },
        _ => { 2 },
    }
}
