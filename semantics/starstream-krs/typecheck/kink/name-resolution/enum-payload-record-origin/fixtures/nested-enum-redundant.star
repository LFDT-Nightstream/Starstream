struct Inner { flag: bool, value: i64 }
enum Side { Left, Right }
enum Choice { Item(Side, Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Side::Left, Inner { flag: true, value }) => { value },
        Choice::Item(Side::Right, Inner { flag: false, value }) => { value },
        Choice::Item(Side::Left, Inner { flag: false, value }) => { value },
        Choice::Item(Side::Right, Inner { flag: true, value }) => { value },
        Choice::Item(Side::Right, Inner { flag: false, value }) => { value },
        Choice::Empty => { 0 },
    }
}
