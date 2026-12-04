enum Choice { Value((bool, bool)), Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value((_, _)) => { 1 },
        Choice::Value((true, _)) => { false },
        Choice::Missing => { 3 },
    }
}
