struct Leaf { value: i64 }
enum Choice { First(Leaf), Second((Option<i64>, bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second((Option::Some(found, extra), true)) => { found },
        Choice::Second(_) => { -1 },
    }
}
