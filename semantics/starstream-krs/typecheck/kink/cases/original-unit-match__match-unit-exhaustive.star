fn alone() -> i64 {
    match () {
        () => {
            1
        },
    }
}

fn in_tuple(b: bool) -> i64 {
    match (b, ()) {
        (true, ()) => {
            1
        },
        (false, ()) => {
            0
        },
    }
}
