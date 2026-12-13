enum Choice { Pick(i64), Missing }
fn identity(choice: Choice) -> Choice { choice }
fn f() -> i64 { match identity(Choice::Missing) { Choice::Missing => { 0 }, Choice::Pick(value) => { value } } }
