enum Choice { Pick(i64), Missing }
fn f(c: Choice) -> i64 {
    let pub Choice::Missing: bool = c else {};
    1
}
