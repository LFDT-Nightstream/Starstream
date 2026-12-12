struct Leaf { value: i64 }
enum Choice { First(Leaf), Second((Option<i64>, bool)) }
fn choose(input: Choice) -> i64 {
    match input {
        Choice::First(Leaf { value }) => { value },
        Choice::Second((Option::Some(found), true)) => { found },
        Choice::Second(_) => { -1 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::First(Leaf { value: 41 })));
    emit Value(choose(Choice::Second((Option::Some(58), true))));
    emit Value(choose(Choice::Second((Option::Some(77), false))));
    emit Value(choose(Choice::Second((Option::None, true))));
}
