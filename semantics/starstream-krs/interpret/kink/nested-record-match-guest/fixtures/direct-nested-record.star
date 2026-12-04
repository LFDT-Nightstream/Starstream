struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
abi Observations { event Value(value: i64); }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { control: _, item: Other { flag: true, value } } => { value + 7 },
        Holder { item: Inner { value, flag: false }, control: _ } => { value + 4 },
        _ => { 9 },
    }
}

test "Observe" {
    emit Value(choose(Holder { control: true, item: Inner { flag: true, value: 50 } }));
    emit Value(choose(Holder { control: false, item: Inner { flag: false, value: 50 } }));
}
