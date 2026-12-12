struct Leaf { value: i64 }
fn choose(input: Option<Leaf>) -> i64 {
    let Option::Some(Leaf { value }) = input else { return -1; };
    value
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Option::Some(Leaf { value: 41 })));
    emit Value(choose(Option::None));
}
