enum Choice { Value ((i64, u8)) }
fn choose(choice: Choice) -> i64 {
    let Choice::Value((value, 0x100)) = choice;
    value
}
