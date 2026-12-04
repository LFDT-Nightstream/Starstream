enum State { Missing, Present }

fn keep(state: State) -> State {
    match state { Present => { Present } }
}

fn copy(value: i64) -> i64 {
    let Present = value;
    Present
}
