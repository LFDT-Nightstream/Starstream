struct Leaf { value: i64 }
enum Choice { Wrap((Leaf, bool)), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((Leaf { value }, true)) = input else { return -1; };
    value
}

abi Observations { event Value(value: i64); }
test "Observe" {
    emit Value(choose(Choice::Wrap((Leaf { value: 37 }, true))));
    emit Value(choose(Choice::Wrap((Leaf { value: 79 }, false))));
    emit Value(choose(Choice::Empty));
}
