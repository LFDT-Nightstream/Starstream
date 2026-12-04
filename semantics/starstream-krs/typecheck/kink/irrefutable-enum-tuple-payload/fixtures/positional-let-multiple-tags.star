enum Choice { Value ((i64, bool)), Missing }
fn choose(choice: Choice) -> i64 {
    let Choice::Value((value, _)) = choice;
    value
}
