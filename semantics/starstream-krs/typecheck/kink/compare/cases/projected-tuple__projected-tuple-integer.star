struct Leaf { value: i64 }
enum Choice { First(Leaf), Second(((i64, bool), bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second(((17, true), false)) => { 17 },
        Choice::Second(_) => { -1 },
    }
}
