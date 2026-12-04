struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
enum Choice { Item(Inner), Named { item: Inner }, Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Other { value, flag: true }) => { value },
        Choice::Item(Other { value, flag: false }) => { value + 1 },
        Choice::Named { item: _ } => { 5 },
        Choice::Empty => { 6 },
        _ => { 9 },
    }
}
