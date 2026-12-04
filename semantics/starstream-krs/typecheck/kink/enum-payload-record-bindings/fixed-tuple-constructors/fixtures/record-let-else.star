struct Leaf { value: i64 }
enum Choice { Wrap((Leaf, bool)), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((Leaf { value }, true)) = input else { return -1; };
    value
}
