enum First {
    Go(i64),
    Stop,
}

enum Second {
    Stop,
    Go(i64),
}

fn pick(c: bool, a: First, b: Second) -> First {
    match c {
        true => { a },
        false => { b },
    }
}
