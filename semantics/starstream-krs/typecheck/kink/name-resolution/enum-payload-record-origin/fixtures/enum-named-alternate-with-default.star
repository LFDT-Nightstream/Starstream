struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
enum Choice { Item(Inner), Named { item: Inner }, Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Named { item: Other { value, flag: true } } => { value },
        Choice::Named { item: Other { value, flag: false } } => { value + 1 },
        Choice::Item(_) => { 5 },
        Choice::Empty => { 6 },
        _ => { 9 },
    }
}
