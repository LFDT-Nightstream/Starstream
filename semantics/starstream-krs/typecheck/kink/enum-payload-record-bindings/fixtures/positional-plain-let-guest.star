struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { flag, value }) = input;
    if (flag) { value } else { -19 }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item(Inner { flag: true, value: 43 })));
    emit Value(choose(Choice::Item(Inner { flag: false, value: 59 })));
}
