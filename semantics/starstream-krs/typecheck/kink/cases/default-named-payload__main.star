enum State {
    Full { value: i64 },
    Empty,
}

utxo Stored {
    storage {
        let mut state: State;
    }

    main fn new() {
        yield();
    }

    pub fn read_default() -> i64 {
        match state {
            State::Full { value } => { value },
            State::Empty => { 99 },
        }
    }
}
