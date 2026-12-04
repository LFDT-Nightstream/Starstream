struct Leaf { value: i64 }
enum Choice { First(Leaf), Second { pair: (Option<i64>, bool) } }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second { pair: (Option::Some(found), true) } => { found },
        Choice::Second { pair: (_, _) } => { -1 },
    }
}
