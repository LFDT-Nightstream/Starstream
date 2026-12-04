struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Left { Item { item: Inner }, Empty }
enum Right { Item { item: Other }, Empty }

fn choose(input: Left) -> i64 {
    match input {
        Right::Item { item: Inner { value, flag: true } } => { value },
        Right::Item { item: Inner { value, flag: false } } => { value + 1 },
        Right::Empty => { 0 },
    }
}
