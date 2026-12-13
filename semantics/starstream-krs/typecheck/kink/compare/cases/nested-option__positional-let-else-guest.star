struct Inner { opt: Option<i64>, flag: bool }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { opt: Option::Some(value), flag: _ }) = input else { return -19; };
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item(Inner { opt: Option::Some(41), flag: true })));
    emit Value(choose(Choice::Item(Inner { opt: Option::None, flag: true })));
    emit Value(choose(Choice::Empty));
}
