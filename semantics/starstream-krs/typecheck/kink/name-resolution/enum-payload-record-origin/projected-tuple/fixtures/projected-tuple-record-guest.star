struct Leaf { value: i64 }
enum Choice { First(Leaf), Second((Leaf, bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second((Leaf { value }, true)) => { value },
        Choice::Second(_) => { -1 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::First(Leaf { value: 41 })));
    emit Value(choose(Choice::Second((Leaf { value: 58 }, true))));
    emit Value(choose(Choice::Second((Leaf { value: 77 }, false))));
}
