struct Leaf { value: i64 }
struct Other { value: i64 }
struct Inner { opt: Option<Leaf> }
enum Choice { First(Leaf), Second(Inner) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second(Inner { opt: Option::Some(Other { value }) }) => { value },
        Choice::Second(Inner { opt: Option::None }) => { -1 },
    }
}
