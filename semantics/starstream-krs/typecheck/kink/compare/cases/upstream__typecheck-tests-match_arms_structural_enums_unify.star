enum First {
    Go(i64),
    Stop,
}

enum Second {
    Go(i64),
    Stop,
}

fn pick(c: bool, a: First, b: Second) -> First {
    match c {
        true => { a },
        false => { b },
    }
}
