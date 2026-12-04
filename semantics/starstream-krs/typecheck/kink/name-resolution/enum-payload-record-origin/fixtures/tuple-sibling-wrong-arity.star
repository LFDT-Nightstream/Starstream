struct Inner { flag: bool, value: i64 }
enum Choice { Item((bool, bool), Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item((true, _, _), Inner { flag: true, value }) => { value },
        _ => { 0 },
    }
}
