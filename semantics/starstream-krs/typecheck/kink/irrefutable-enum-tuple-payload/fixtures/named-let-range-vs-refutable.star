enum Choice { Value { pair: (i64, u8) } }
fn choose(choice: Choice) -> i64 {
    let Choice::Value { pair: (value, 0x100) } = choice;
    value
}
