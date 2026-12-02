abi MatchBoundary {
    event Seen(id: i32);
}

fn marked(value: bool) -> bool {
    emit Seen(1);
    value
}

script fn choose_flag(value: bool) -> u8 {
    match marked(value) {
        true => { 20 },
        false => { 10 },
    }
}

script fn choose_unit() -> u8 {
    match () {
        () => { 7 },
    }
}
