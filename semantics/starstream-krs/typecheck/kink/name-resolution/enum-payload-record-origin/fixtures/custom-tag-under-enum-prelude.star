enum Flag { On, Off }
struct Leaf { value: i64 }
enum Choice { Item(Option<Flag>, Leaf), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Option::Some(Flag::On), Leaf { value }) => { value },
        _ => { 0 },
    }
}
