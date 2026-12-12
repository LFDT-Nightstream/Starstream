struct Leaf { value: i64 }
enum Choice { Wrap(((Option<i64>, bool), bool)), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap(((Option::Some(value), true), _)) = input else { return -1; };
    value
}
