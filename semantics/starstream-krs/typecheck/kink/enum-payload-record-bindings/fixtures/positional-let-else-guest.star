struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { value, flag: true }) = input else { return -19; };
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item(Inner { flag: true, value: 42 })));
    emit Value(choose(Choice::Item(Inner { flag: false, value: 58 })));
    emit Value(choose(Choice::Empty));
}
