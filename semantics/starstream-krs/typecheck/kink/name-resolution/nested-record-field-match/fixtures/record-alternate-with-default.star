struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
enum Choice { Item(Inner), Named { item: Inner }, Empty }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { item: Other { value, flag: true }, control: _ } => { value },
        Holder { item: Other { value, flag: false }, control: _ } => { value + 1 },
        _ => { 9 },
    }
}
