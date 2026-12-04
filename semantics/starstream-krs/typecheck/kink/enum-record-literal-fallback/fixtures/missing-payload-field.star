enum Choice { Hit { code: bool, value: i64 }, Missing }
fn check(choice: Choice) -> i64 {
    let Choice::Hit { code: true } = choice else { return -1; };
    42
}
