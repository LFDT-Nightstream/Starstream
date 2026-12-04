enum Choice { Value { pair: (u8, bool) } }
fn choose(choice: Choice) -> i64 {
    let Choice::Value { pair: (0x100, 42) } = choice;
    0
}
