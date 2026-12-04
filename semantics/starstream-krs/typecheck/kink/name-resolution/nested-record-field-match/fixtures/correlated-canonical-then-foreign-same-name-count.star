struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
enum Choice { Item(Inner), Named { item: Inner }, Empty }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { control: true, item: Inner { flag: _, value: _ } } => { 11 },
        Holder { control: true, item: Other { flag: _, value: _ } } => { 11 },
        Holder { control: false, item: Inner { flag: _, value: _ } } => { 11 },
    }
}
