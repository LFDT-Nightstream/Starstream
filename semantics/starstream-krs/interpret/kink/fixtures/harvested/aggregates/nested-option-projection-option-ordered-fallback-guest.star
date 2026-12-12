struct Leaf { value: i64 }
struct Inner { opt: Option<i64> }
enum Choice { First(Leaf), Second(Inner) }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second(Inner { opt: Option::Some(17) }) => { 170 },
        Choice::Second(Inner { opt: Option::Some(value) }) => { value },
        _ => { -19 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::First(Leaf { value: 41 })));
    emit Value(choose(Choice::Second(Inner { opt: Option::Some(17) })));
    emit Value(choose(Choice::Second(Inner { opt: Option::Some(57) })));
    emit Value(choose(Choice::Second(Inner { opt: Option::None })));
}
