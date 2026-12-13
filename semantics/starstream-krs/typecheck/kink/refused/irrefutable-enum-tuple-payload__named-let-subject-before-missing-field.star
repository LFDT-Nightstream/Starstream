enum Choice { Value { pair: (i64, bool), marker: bool } }
fn choose(choice: i64) -> i64 {
    let Choice::Value { pair: (value, _) } = choice;
    0
}
