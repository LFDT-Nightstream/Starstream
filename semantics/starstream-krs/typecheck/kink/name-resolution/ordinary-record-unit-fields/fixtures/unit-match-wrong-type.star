struct Inner { value: i64 }
struct Holder { item: Inner, empty: bool }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { item: Inner { value }, empty: () } => { value },
    }
}
