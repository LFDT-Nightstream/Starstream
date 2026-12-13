enum Choice { Pick { value: i64 }, Missing }
fn f(choice: Choice) -> i64 { let Choice::Pick = choice else { return 0; }; 1 }
