enum Choice { Value((bool, bool)), Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value((true, _)) => { 1 },
        Choice::Value((_, true)) => { 2 },
        Choice::Value((false, false)) => { 4 },
        Choice::Missing => { 3 },
    }
}
