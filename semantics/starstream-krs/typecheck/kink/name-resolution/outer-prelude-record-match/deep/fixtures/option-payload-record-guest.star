struct Leaf { value: i64 }
struct Inner { opt: Option<Leaf> }
enum Choice { First(Leaf), Second(Inner) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second(Inner { opt: Option::Some(Leaf { value }) }) => { value },
        Choice::Second(Inner { opt: Option::None }) => { -1 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::First(Leaf { value: 41 })));
    emit Value(choose(Choice::Second(Inner { opt: Option::Some(Leaf { value: 57 }) })));
    emit Value(choose(Choice::Second(Inner { opt: Option::None })));
}
