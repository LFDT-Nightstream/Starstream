struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
enum Choice { Item(Inner), Named { item: Inner }, Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Inner { value, flag: true }) => { value },
        Choice::Item(Inner { value, flag: false }) => { value + 1 },
        Choice::Named { item: _ } => { 5 },
        Choice::Empty => { 6 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose(Choice::Item(Inner { flag: true, value: 41 })));
    emit Value(choose(Choice::Item(Inner { flag: false, value: 57 })));
    emit Value(choose(Choice::Named { item: Inner { flag: false, value: 6 } }));
    emit Value(choose(Choice::Empty));
}
