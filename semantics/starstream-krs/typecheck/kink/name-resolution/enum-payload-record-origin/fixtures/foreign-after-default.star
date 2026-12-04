struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        _ => { 0 },
        Choice::Item(Other { flag: true, value }) => { value },
    }
}
