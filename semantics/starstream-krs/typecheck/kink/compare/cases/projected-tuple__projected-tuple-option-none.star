struct Leaf { value: i64 }
enum Choice { First(Leaf), Second((Option<i64>, bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second((Option::None, true)) => { 17 },
        Choice::Second(_) => { -1 },
    }
}
