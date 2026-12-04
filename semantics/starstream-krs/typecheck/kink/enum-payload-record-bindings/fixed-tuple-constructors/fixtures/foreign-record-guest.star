struct Leaf { value: i64 }
struct Brother { value: i64 }
enum Choice { Wrap((Leaf, bool)), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((Brother { value }, true)) = input else { return -1; };
    value
}

abi Observations { event Value(value: i64); }
test "Observe" {
    emit Value(choose(Choice::Wrap((Leaf { value: 51 }, true))));
    emit Value(choose(Choice::Wrap((Leaf { value: 52 }, false))));
}
