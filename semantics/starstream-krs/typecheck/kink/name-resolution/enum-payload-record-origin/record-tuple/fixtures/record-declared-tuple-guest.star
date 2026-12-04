enum Payload { Pair((Option<i64>, bool)) }
struct Holder { tag: Payload }
enum Outer { Wrap(Holder) }
fn choose(input: Outer) -> i64 {
    match input {
        Outer::Wrap(Holder { tag: Payload::Pair((Option::Some(value), true)) }) => { value },
        _ => { -1 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Outer::Wrap(Holder { tag: Payload::Pair((Option::Some(41), true)) })));
    emit Value(choose(Outer::Wrap(Holder { tag: Payload::Pair((Option::Some(58), false)) })));
    emit Value(choose(Outer::Wrap(Holder { tag: Payload::Pair((Option::None, true)) })));
}
