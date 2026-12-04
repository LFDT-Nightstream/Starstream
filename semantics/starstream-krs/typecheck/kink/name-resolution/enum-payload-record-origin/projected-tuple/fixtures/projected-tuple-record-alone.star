struct Leaf { value: i64 }
enum Choice { First, Second((Leaf, bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First => { 0 },
        Choice::Second((Leaf { value }, _)) => { value },
    }
}
