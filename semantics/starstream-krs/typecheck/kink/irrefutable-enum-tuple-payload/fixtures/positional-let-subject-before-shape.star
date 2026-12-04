enum Choice { Value((i64, bool)) }
fn choose(choice: i64) -> i64 {
    let Choice::Value((bound, _, _)) = choice;
    0
}
