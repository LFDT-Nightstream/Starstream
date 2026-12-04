struct Leaf { value: i64 }
struct Inner { opt: Option<i64> }
enum Choice { First(Leaf), Second(Inner) }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second(Inner { opt: Option::Some(value) }) => { value },
        Choice::Second(Inner { opt: Option::Some(value) }) => { value },
        _ => { -19 },
    }
}
