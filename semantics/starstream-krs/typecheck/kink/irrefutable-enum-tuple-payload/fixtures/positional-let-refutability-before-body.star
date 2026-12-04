enum Choice { Value((i64, bool)) }
fn choose(choice: Choice) -> i64 {
    let Choice::Value((bound, true)) = choice;
    false
}
