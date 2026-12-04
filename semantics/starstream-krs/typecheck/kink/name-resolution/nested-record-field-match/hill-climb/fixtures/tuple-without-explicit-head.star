struct Inner { value: i64 }
struct Holder { item: Inner, pair: (bool, bool) }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { item: Inner { value }, pair: _ } => { value },
    }
}
