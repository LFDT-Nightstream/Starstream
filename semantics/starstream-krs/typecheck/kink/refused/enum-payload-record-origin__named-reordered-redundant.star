struct Inner { flag: bool, value: i64 }
enum Side { Data { signal: bool, spare: bool }, Empty }
enum Choice { Item(Side, Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Side::Data { spare: _, signal: true }, Inner { flag: true, value }) => { value },
        Choice::Item(Side::Data { signal: false, spare: _ }, Inner { flag: false, value }) => { value },
        Choice::Item(Side::Data { spare: _, signal: true }, Inner { flag: false, value }) => { value },
        Choice::Item(Side::Data { signal: false, spare: _ }, Inner { flag: true, value }) => { value },
        Choice::Item(Side::Data { signal: true, spare: _ }, Inner { flag: false, value }) => { value },
        Choice::Item(Side::Empty, Inner { value, flag: _ }) => { value },
        Choice::Empty => { 0 },
    }
}
