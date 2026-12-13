struct Inner { flag: bool, value: i64 }
enum Choice { Item(((bool, bool), bool), Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(((true, _), _), Inner { flag: true, value }) => { value },
        Choice::Item(((false, _), _), Inner { flag: false, value }) => { value },
        Choice::Item(((true, _), _), Inner { flag: false, value }) => { value },
        Choice::Item(((false, _), _), Inner { flag: true, value }) => { value },
        Choice::Empty => { 0 },
    }
}
