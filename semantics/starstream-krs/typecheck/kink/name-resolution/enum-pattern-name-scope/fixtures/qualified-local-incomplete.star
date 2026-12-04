enum State { Missing, Present }

fn choose(state: State) -> i64 {
    match state { State::Present => { 1 } }
}
