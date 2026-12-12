enum State { Empty, Value(i64) }

fn choose(input: (State, bool)) -> i64 {
    let (State::Value(value), true) = input else { return -1; };
    value
}
