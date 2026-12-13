script fn read() -> i64 {
    let mut state: Option<i64> = Option::None;
    state = Option::Some(7);
    match state {
        Option::Some(value) => { value },
        Option::None => { 0 },
    }
}
