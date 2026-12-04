struct Inner { flag: bool, value: i64 }
enum Choice { Named { item: Inner }, Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Named { item: Inner { value, flag: true } } = input else { return -19; };
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Named { item: Inner { flag: true, value: 41 } }));
    emit Value(choose(Choice::Named { item: Inner { flag: false, value: 57 } }));
    emit Value(choose(Choice::Empty));
}
