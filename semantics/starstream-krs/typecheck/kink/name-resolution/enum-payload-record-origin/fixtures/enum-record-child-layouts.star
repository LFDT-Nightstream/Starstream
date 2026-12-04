struct Leaf { value: i64 }
struct Outer { child: Leaf, flags: (bool, bool) }
enum Choice { Item(Outer), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Outer { child: Leaf { value }, flags: (true, _) }) => { value },
        _ => { 0 },
    }
}
