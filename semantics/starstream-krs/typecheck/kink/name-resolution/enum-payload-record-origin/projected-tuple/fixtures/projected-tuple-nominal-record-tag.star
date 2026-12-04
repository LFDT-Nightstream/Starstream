struct Leaf { value: i64 }
enum Signal { On { value: i64 }, Off }
enum Choice { First(Leaf), Second((Signal, bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second((Signal::On { value }, true)) => { value },
        Choice::Second(_) => { -1 },
    }
}
