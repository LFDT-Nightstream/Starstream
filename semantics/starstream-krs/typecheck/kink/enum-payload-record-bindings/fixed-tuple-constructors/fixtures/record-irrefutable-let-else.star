struct Leaf { value: i64 }
enum Choice { Wrap((Leaf, bool)) }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((Leaf { value }, _)) = input else { return -1; };
    value
}
