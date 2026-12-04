enum Choice { Value (i64, (i64, bool)) }
fn choose(choice: i64) -> i64 {
    let Choice::Value((value, _)) = choice;
    0
}
