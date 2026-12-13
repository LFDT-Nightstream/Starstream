struct Inner { flag: bool, value: i64 }
enum Choice { Named { item: Inner } }

fn choose(input: Choice) -> i64 {
    let Choice::Named { item: Inner { value, flag } } = input;
    if (flag) { value } else { -19 }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Named { item: Inner { flag: true, value: 44 } }));
    emit Value(choose(Choice::Named { item: Inner { flag: false, value: 60 } }));
}
