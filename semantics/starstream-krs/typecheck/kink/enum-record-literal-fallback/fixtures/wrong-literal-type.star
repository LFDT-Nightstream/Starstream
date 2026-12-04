enum Choice { Hit { code: bool }, Missing }
fn check(choice: Choice) -> i64 {
    let Choice::Hit { code: 7 } = choice else { return -1; };
    42
}
