enum Choice { Hit { code: u8 }, Missing }
fn check(choice: Choice) -> i64 {
    let Choice::Hit { code: 0x100 } = choice else { return -1; };
    42
}
