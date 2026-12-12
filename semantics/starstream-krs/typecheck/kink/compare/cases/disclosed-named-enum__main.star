enum State {
    Empty,
    Full(i64),
}

utxo Stored {
    storage {
        let mut state: State;
    }

    main fn new() {
        state = disclose(State::Full(7));
        yield();
    }
}
