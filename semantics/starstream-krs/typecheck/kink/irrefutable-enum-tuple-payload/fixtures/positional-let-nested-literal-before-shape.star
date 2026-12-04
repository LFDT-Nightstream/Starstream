enum Choice { Value(((i64, bool), i64)) }
fn choose(choice: Choice) -> i64 {
    let Choice::Value(((true, _), (_, _))) = choice;
    0
}
