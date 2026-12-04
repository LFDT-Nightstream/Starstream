struct Leaf { value: i64 }
enum State { Missing, Ready { value: i64 } }
enum Choice { Wrap { pair: (State, bool) }, Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Wrap { pair: (State::Ready { value }, true) } = input else { return -1; };
    value
}
