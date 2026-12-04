struct Inner { flag: bool, value: i64 }
enum Choice { Item((), Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item((), Inner { flag: true, value }) => { value },
        Choice::Item(_, Inner { flag: false, value }) => { value },
        Choice::Item((), Inner { flag: false, value }) => { value },
        Choice::Empty => { 0 },
    }
}
