struct Leaf { value: i64 }
enum Choice { Wrap((Option<i64>, bool)), Empty }

fn choose(input: Choice) -> i64 {
    let mut Choice::Wrap((Option::Some(value), true)): Choice = input else { return -1; };
    value = value + 1;
    value
}

abi Observations { event Value(value: i64); }
test "Observe" {
    emit Value(choose(Choice::Wrap((Option::Some(37), true))));
    emit Value(choose(Choice::Wrap((Option::Some(79), false))));
    emit Value(choose(Choice::Wrap((Option::None, true))));
    emit Value(choose(Choice::Empty));
}
