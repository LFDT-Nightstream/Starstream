struct Inner { value: i64 }
struct Holder { item: Inner }
fn choose(input: Holder) -> i64 {
    match input {
        Holder { item: Inner { value: 1 } } => { 11 },
        Holder { item: Inner { value: 0x1 } } => { 22 },
        _ => { 33 },
    }
}
