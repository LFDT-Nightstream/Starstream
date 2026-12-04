struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Side { Leaf(Inner), Empty }
enum Lookalike { Leaf(Other), Empty }
enum Choice { Item(Side, Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Lookalike::Leaf(Other { flag: _, value: _ }), Inner { flag: _, value }) => { value },
        Choice::Item(Side::Empty, Inner { flag: _, value }) => { value },
        Choice::Empty => { 0 },
    }
}
