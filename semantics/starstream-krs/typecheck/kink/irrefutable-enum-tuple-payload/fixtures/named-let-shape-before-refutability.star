enum Choice { Value { pair: i64 }, Missing }
fn choose(choice: Choice) -> i64 {
    let Choice::Value { pair: (bound, _) } = choice;
    0
}
