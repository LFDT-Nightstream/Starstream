enum Choice { Pick(i64), Missing }
fn f(c: Choice) -> i64 {
    let mut Choice::Pick = c else {};
    1
}
