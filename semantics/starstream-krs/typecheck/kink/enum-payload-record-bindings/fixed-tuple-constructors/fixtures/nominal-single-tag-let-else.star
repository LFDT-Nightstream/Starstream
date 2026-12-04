struct Leaf { value: i64 }
enum State { Ready(i64) }
enum Choice { Wrap((State, bool)) }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((State::Ready(value), _)) = input else { return -1; };
    value
}
