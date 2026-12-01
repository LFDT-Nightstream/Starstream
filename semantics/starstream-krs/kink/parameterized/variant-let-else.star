enum Amount {
    Empty,
    Exact(i64),
}

script fn inspect(present: bool) -> i64 {
    let amount = if (present) {
        Amount::Exact(-5)
    } else {
        Amount::Empty
    };
    let Amount::Exact(value) = amount else {
        return 0;
    };
    value
}
