enum Choice { Value(i64), Missing }
fn choose(choice: Choice) -> i64 {
    let Choice::Value((bound, _)) = choice;
    0
}
