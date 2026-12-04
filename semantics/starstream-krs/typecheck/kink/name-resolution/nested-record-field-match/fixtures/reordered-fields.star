struct Inner { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
fn choose(input: Holder) -> i64 {
    match input {
        Holder { item: Inner { value: _, flag: true }, control: _ } => { 11 },
        Holder { control: _, item: Inner { flag: false, value: _ } } => { 22 },
    }
}
