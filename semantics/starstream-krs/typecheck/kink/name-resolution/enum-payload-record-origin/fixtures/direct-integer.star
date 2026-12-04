struct Inner { flag: bool, value: i64 }
enum Choice { Item(i64, Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(0, Inner { flag: true, value }) => { value },
        _ => { 0 },
    }
}
