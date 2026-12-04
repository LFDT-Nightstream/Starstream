enum Choice { Value((bool, bool)), Missing }
fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value((true, _)) => { 1 },
        Choice::Value((false, _)) => { 2 },
        Choice::Missing => { 3 },
    }
}
