struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        _ => { 0 },
        Choice::Item(Other { flag: true, value }) => { value },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item(Inner { flag: true, value: 67 })));
    emit Value(choose(Choice::Empty));
}
