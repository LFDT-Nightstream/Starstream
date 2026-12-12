enum Choice { Pick { value: i64 } }
fn f(choice: Choice) -> i64 { let Choice::Pick { value } = choice; value }
