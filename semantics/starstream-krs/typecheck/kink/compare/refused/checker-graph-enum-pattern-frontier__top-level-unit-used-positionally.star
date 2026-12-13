enum Choice { Named { data: i64 }, Empty }

fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Empty() => { 1 },
        _ => { 2 },
    }
}
