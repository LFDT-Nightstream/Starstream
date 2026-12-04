struct Leaf { value: i64 }
enum State { Missing, Ready(i64) }
enum Choice { Wrap((State, i64)), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((State::Ready(value, extra), true)) = input else { return -1; };
    value
}
