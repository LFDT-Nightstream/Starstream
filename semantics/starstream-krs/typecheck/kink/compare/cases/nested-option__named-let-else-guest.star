struct Inner { opt: Option<i64>, flag: bool }
enum Choice { Item { item: Inner }, Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item { item: Inner { flag: true, opt: Option::Some(value) } } = input else { return -19; };
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item { item: Inner { opt: Option::Some(42), flag: true } }));
    emit Value(choose(Choice::Item { item: Inner { opt: Option::Some(44), flag: false } }));
    emit Value(choose(Choice::Item { item: Inner { opt: Option::None, flag: true } }));
    emit Value(choose(Choice::Empty));
}
