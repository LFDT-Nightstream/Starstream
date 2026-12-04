struct Leaf { value: i64 }
enum Choice { Wrap((Option<i64>, bool)), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((Option::None, _)) = input else { return -1; };
    17
}
