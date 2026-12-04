enum Choice { Hit { code: bool, value: i64 }, Missing }
fn check(choice: Choice) -> i64 {
    let Choice::Hit { unknown: true, value } = choice else { return -1; };
    value
}
