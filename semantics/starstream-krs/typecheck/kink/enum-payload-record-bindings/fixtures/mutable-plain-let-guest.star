struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Choice) -> i64 {
    let mut Choice::Item(Inner { flag, value }) = input;
    value = value + 2;
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item(Inner { flag: true, value: 46 })));
}
