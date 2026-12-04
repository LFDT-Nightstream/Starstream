enum Choice { Value { pair: ((i64, bool), i64) } }
fn choose(choice: Choice) -> i64 {
    let Choice::Value { pair: ((true, _), (_, _)) } = choice;
    0
}
