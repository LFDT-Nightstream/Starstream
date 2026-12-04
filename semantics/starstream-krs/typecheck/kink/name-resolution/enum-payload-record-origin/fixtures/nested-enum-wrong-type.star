struct Inner { flag: bool, value: i64 }
enum Side { Left, Right }
enum Choice { Item(bool, Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Side::Left, Inner { flag: true, value }) => { value },
        _ => { 0 },
    }
}
