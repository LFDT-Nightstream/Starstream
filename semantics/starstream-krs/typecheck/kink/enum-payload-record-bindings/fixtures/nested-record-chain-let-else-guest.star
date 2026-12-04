struct Inner { flag: bool, value: i64 }
struct Outer { item: Inner, extra: i64 }
enum Choice { Item(Outer), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Outer { extra, item: Inner { value, flag: true } }) = input else { return -19; };
    value + extra
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item(Outer { item: Inner { flag: true, value: 49 }, extra: 5 })));
    emit Value(choose(Choice::Item(Outer { item: Inner { flag: false, value: 61 }, extra: 6 })));
    emit Value(choose(Choice::Empty));
}
