struct Inner { flag: bool, value: i64 }
enum Choice { Item(Option<bool>, Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Option::Some(true), Inner { flag: true, value }) => { value },
        Choice::Item(Option::Some(false), Inner { flag: false, value }) => { value },
        Choice::Item(Option::Some(true), Inner { flag: false, value }) => { value },
        Choice::Item(Option::Some(false), Inner { flag: true, value }) => { value },
        Choice::Item(Option::None, Inner { value, flag: _ }) => { value },
        Choice::Empty => { 0 },
    }
}
