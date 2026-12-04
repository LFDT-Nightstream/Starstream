struct Inner { flag: bool, value: i64 }
enum Choice { Item(bool, Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(true, Inner { flag: true, value }) => { value },
        Choice::Item(false, Inner { flag: false, value }) => { value },
        Choice::Item(true, Inner { flag: false, value }) => { value },
        Choice::Item(false, Inner { flag: true, value }) => { value },
        Choice::Item(false, Inner { flag: true, value }) => { value },
        Choice::Empty => { 0 },
    }
}
