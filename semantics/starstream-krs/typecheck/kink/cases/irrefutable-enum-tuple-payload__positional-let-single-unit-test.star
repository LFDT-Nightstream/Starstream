enum Choice { Value ((i64, ())) }
fn choose(choice: Choice) -> i64 {
    let Choice::Value((value, ())) = choice;
    value
}
