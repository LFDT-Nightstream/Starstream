enum Inner {
    Ready,
    Waiting
}

enum Outer {
    Wrapped(Inner),
    Bare
}

script fn read() -> i64 {
    let value = Outer::Wrapped(Inner::Ready);
    match value {
        Outer::Wrapped(Inner::Ready) => { 42 },
        _ => { 0 }
    }
}
