struct Leaf { value: i64 }
enum Signal { On, Off }
enum Choice { First(Leaf), Second((Signal, bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second((Signal::On, true)) => { 17 },
        Choice::Second(_) => { -1 },
    }
}
