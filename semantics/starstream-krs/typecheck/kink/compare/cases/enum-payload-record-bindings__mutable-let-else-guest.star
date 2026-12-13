struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let mut Choice::Item(Inner { flag: true, value }) = input else { return -19; };
    value = value + 2;
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item(Inner { flag: true, value: 47 })));
    emit Value(choose(Choice::Item(Inner { flag: false, value: 60 })));
    emit Value(choose(Choice::Empty));
}
