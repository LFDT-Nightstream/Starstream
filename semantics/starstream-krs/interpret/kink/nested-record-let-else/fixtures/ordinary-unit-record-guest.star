struct Inner { value: i64 }
struct Holder { item: Inner, empty: () }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { item: Inner { value }, empty: () } => { value },
    }
}

fn bind(input: Holder) -> i64 {
    let Holder { empty: (), item } = input;
    item.value
}

abi Observations { event Value(value: i64); }

test "Ordinary record unit fields" {
    let first = Holder { item: Inner { value: 42 }, empty: () };
    let second = Holder { item: Inner { value: 57 }, empty: () };
    emit Value(disclose(choose(first)));
    emit Value(disclose(bind(second)));
}
