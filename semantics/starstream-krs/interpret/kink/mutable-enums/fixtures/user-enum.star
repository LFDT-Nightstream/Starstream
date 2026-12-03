enum State {
    Empty,
    Full(i64),
}

script fn read(clear: i64) -> i64 {
    let mut state = State::Empty;
    state = State::Full(42);
    if (clear == 1) {
        state = State::Empty;
    }
    match state {
        State::Full(value) => { value },
        State::Empty => { 0 },
    }
}
