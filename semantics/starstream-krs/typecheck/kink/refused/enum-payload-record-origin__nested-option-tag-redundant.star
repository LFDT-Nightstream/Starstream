enum Flag { On, Off }
struct Leaf { ready: bool }
enum Choice { Item(Option<Flag>, Leaf), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Option::Some(Flag::On), Leaf { ready: true }) => { 1 },
        Choice::Item(Option::Some(Flag::On), Leaf { ready: false }) => { 0 },
        Choice::Item(Option::Some(Flag::Off), Leaf { ready: _ }) => { 2 },
        Choice::Item(Option::Some(Flag::Off), Leaf { ready: _ }) => { 2 },
        Choice::Item(Option::None, Leaf { ready: _ }) => { 3 },
        Choice::Empty => { 4 },
    }
}
