struct Leaf { value: i64 }
fn choose(input: Option<Leaf>) -> i64 {
    match input {
        Option::Some(Leaf { value }) => { value },
        Option::None => { -1 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Option::Some(Leaf { value: 41 })));
    emit Value(choose(Option::None));
}
