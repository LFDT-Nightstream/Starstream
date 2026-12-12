enum Choice { Value { pair: (i64, bool) }, Missing }
fn choose(choice: Choice) -> i64 {
    let Choice::Value { pair: (value, _) } = choice;
    value
}
