struct Leaf { value: i64 }
enum Choice { First(Leaf), Second((i64, Leaf)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second((true, Leaf { nonexistent: value })) => { value },
        Choice::Second(_) => { -1 },
    }
}
