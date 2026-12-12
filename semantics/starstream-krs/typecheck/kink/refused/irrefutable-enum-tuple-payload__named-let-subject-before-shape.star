enum Choice { Value { pair: (i64, bool) } }
fn choose(choice: i64) -> i64 {
    let Choice::Value { pair: (bound, _, _) } = choice;
    0
}
