struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Left { Item(Inner), Empty }
enum Right { Item(Other), Empty }

fn choose(input: Left) -> i64 {
    match input {
        Right::Item(Other { value, flag: true }) => { value },
        Right::Item(Other { value, flag: false }) => { value + 1 },
        Right::Empty => { 0 },
    }
}
