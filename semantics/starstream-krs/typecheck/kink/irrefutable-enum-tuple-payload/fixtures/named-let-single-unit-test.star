enum Choice { Value { pair: (i64, ()) } }
fn choose(choice: Choice) -> i64 {
    let Choice::Value { pair: (value, ()) } = choice;
    value
}
