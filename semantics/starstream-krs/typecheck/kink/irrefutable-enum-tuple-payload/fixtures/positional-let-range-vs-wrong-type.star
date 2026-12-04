enum Choice { Value((u8, bool)) }
fn choose(choice: Choice) -> i64 {
    let Choice::Value((0x100, 42)) = choice;
    0
}
