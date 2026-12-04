struct Leaf { value: i64 }
enum State { Missing, Ready(i64) }
enum Choice { Wrap((i64, State)), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap((true, State::Ready(value, extra))) = input else { return -1; };
    value
}
