struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        _ => { 0 },
        Choice::Item(Inner { flag: true, value }) => { value },
    }
}
