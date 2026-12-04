struct Inner { flag: bool, value: i64 }
enum Choice { Item { record: Inner, unit: () }, Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item { unit: (), record: Inner { flag: true, value } } => { value },
        Choice::Item { record: Inner { value, flag: false }, unit: _ } => { value },
        Choice::Empty => { 0 },
    }
}
