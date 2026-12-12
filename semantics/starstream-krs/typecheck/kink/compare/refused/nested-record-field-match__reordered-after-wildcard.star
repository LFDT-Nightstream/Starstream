struct Inner { flag: bool, value: i64 }
struct Holder { item: Inner, control: bool }
fn choose(input: Holder) -> i64 {
    match input {
        Holder { control: true, item: Inner { value: _, flag: _ } } => { 11 },
        Holder { item: Inner { flag: true, value: _ }, control: true } => { 22 },
        _ => { 33 },
    }
}
