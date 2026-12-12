struct Leaf { value: i64 }
enum Choice { First(Leaf), Second((Leaf, bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second((Leaf { nonexistent: value }, true)) => { value },
        Choice::Second(_) => { -1 },
    }
}
